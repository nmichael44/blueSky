package bluesky.ui

import bluesky.core.model.{ EntityId, GameState, PlayerId }
import bluesky.core.scenario.{ Scenario, Skirmish160x160, Skirmish80x56 }
import bluesky.core.world.{ StaticMap, Tile }
import bluesky.engine.RenderFrame
import munit.FunSuite

final class TerrainHeightSuite extends FunSuite:
  private inline val Tol = 1e-3
  private inline val StrictTol = 1e-6

  private val viewport: Viewport = Viewport(1280.0, 820.0, 40.0)

  test("TerrainHeight keeps walkable low and high ground flat and slopes ramps smoothly"):
    val map: StaticMap = StaticMap.fromBuilder(10, 6): (x, y) =>
      if x < 4 then Tile.openAt(1)
      else if x == 4 || x == 5 then
        if y >= 2 && y <= 3 then Tile.rampAt(1) else Tile.wallAt(1)
      else Tile.Open

    val terrain: TerrainHeight = TerrainHeight.fromMap(map)
    assert(!terrain.isFlat)
    assert(terrain.maxHeight >= TerrainHeight.ElevationStepHeight)

    // Walkable high ground is flat right up to its edge
    for
      x <- Vector(0.5, 2.25, 3.75, 4.0)
      y <- Vector(0.5, 2.5, 5.5)
    do assertEqualsDouble(terrain.heightAt(x, y), TerrainHeight.ElevationStepHeight, StrictTol)

    // Walkable low ground is flat at 0
    for
      x <- Vector(6.0, 7.25, 9.5)
      y <- Vector(0.5, 2.5, 5.5)
    do assertEqualsDouble(terrain.heightAt(x, y), 0.0, StrictTol)

    // Ramp descends monotonically from x = 4.0 (1.5) to x = 6.0 (0.0)
    val rampSamples: Vector[Double] = Vector(4.0, 4.5, 5.0, 5.5, 6.0).map(terrain.heightAt(_, 3.0))
    assertEqualsDouble(rampSamples.head, TerrainHeight.ElevationStepHeight, StrictTol)
    assertEqualsDouble(rampSamples.last, 0.0, StrictTol)
    assertEqualsDouble(rampSamples(2), TerrainHeight.ElevationStepHeight * 0.5, 0.05)
    rampSamples.sliding(2).foreach(pair => assert(pair(0) > pair(1), s"Ramp did not descend: $rampSamples"))

    // Cliff wall tiles rise cleanly above low ground
    assert(terrain.heightAt(4.5, 0.5) > 0.8)
    assert(terrain.heightAt(5.5, 0.5) > 0.8)

  test("Skirmish160x160 and Skirmish80x56 build expected plateaus, ramps, flat chokes, and ridges"):
    val t160: TerrainHeight = TerrainHeight.fromMap(Skirmish160x160.rules.map)
    // P1 main plateau vs natural low ground vs connecting 2-tile main ramp (x = 27, y in 117..119)
    assertEqualsDouble(t160.heightAt(16.0, 140.0), TerrainHeight.ElevationStepHeight, StrictTol)
    assertEqualsDouble(t160.heightAt(27.0, 114.0), 0.0, StrictTol)
    val midMainRamp: Double = t160.heightAt(27.0, 118.0)
    assert(midMainRamp > 0.4 && midMainRamp < 1.1, s"Unexpected mid-ramp height: $midMainRamp")
    // Low-ground natural wall rises into a 3D rock ridge
    assert(t160.heightAt(44.0, 88.0) > 1.0)

    val t80: TerrainHeight = TerrainHeight.fromMap(Skirmish80x56.rules.map)
    // Elevated bases, sloped 1-tile base ramp, flat center unbuildable choke, raised center rock wall
    assertEqualsDouble(t80.heightAt(10.0, 28.0), TerrainHeight.ElevationStepHeight, StrictTol)
    assertEqualsDouble(t80.heightAt(40.0, 28.0), 0.0, StrictTol)
    assert(t80.heightAt(23.5, 28.0) > 0.4 && t80.heightAt(23.5, 28.0) < 1.1)
    assert(t80.heightAt(40.0, 20.0) > 1.0)

  test("Camera.screenToWorld and zoomAt round-trip accurately on low ground, high ground, and ramps"):
    val terrain: TerrainHeight = TerrainHeight.fromMap(Skirmish160x160.rules.map)
    val cam: Camera = Camera(26.0, 122.0, Camera.DefaultDistance, viewport)

    val testPoints: Vector[(Double, Double)] = Vector(
      (16.5, 134.0), // high-ground main base
      (27.0, 118.0), // sloped main ramp
      (27.0, 112.0), // low-ground natural
    )
    testPoints.foreach: (wx, wy) =>
      val wz: Double = terrain.heightAt(wx, wy)
      val screen: ScreenPoint = cam.project(wx, wy, wz)
      val (hitX, hitY) = cam.screenToWorld(screen.x, screen.y, terrain)
      assertEqualsDouble(hitX, wx, Tol)
      assertEqualsDouble(hitY, wy, Tol)

    // Zooming keeps a high-ground point anchored under the cursor
    val highScreen: ScreenPoint = cam.project(18.0, 130.0, terrain.heightAt(18.0, 130.0))
    val zoomed: Camera = cam.zoomAt(1.35, highScreen.x, highScreen.y, terrain)
    val (afterX, afterY) = zoomed.screenToWorld(highScreen.x, highScreen.y, terrain)
    assertEqualsDouble(afterX, 18.0, Tol)
    assertEqualsDouble(afterY, 130.0, Tol)

  test("WorldPicking selects elevated units at their 3D heightfield screen position"):
    val terrain: TerrainHeight = TerrainHeight.fromMap(Skirmish160x160.rules.map)
    val state: GameState = Skirmish160x160.buildInitialState(Scenario.DefaultSeed)
    val p1: PlayerId = Skirmish160x160.Player1
    val (unitId, unitBase) = state.entities
      .collectFirst { case (id, base) if base.owner == p1 && !base.spec.isBuilding => (EntityId(id), base) }
      .get
    val wx: Double = unitBase.transform.position.x.toDouble
    val wy: Double = unitBase.transform.position.y.toDouble
    val cam: Camera = Camera(wx, wy, Camera.DefaultDistance, viewport)
    val wz: Double = BodyHeight.surfaceZ(unitBase, wx, wy, terrain) + BodyHeight.center(unitBase)
    val projected: ScreenPoint = cam.project(wx, wy, wz)
    val picked: Set[EntityId] =
      WorldPicking.selectSingleAt(projected.x, projected.y, cam, RenderFrame(state, state, 0L), 1.0, p1, terrain)
    assertEquals(picked, Set(unitId))

  test("clampedToMap with maxGroundHeight keeps elevated northern-edge buildings below the HUD bar"):
    val maxH: Double = TerrainHeight.ElevationStepHeight
    val north: Camera =
      Camera(40.0, -100.0, Camera.DefaultDistance, viewport).clampedToMap(160, 160, maxH)
    val highest: ScreenPoint = north.project(40.0, 0.0, maxH + 2.0)
    assert(highest.y >= viewport.topInsetPx - Tol, s"Covered by HUD bar: ${highest.y}")

  test("ProjectileArcCache flies smoothly over a rock wall without sharp jumps and prunes finished shells"):
    val map: StaticMap = StaticMap.fromBuilder(16, 6): (x, _) =>
      if x == 7 || x == 8 then Tile.Wall else Tile.Open
    val terrain: TerrainHeight = TerrainHeight.fromMap(map)
    val cache: ProjectileArcCache = new ProjectileArcCache()
    val samples: Vector[Double] = (2 to 13).toVector.map: step =>
      val (zNow, _, _, _) = cache.sampleArc(rawId = 99, sx = step.toDouble, sy = 3.0, tx = 13.5, ty = 3.0, terrain)
      assert(zNow > terrain.heightAt(step.toDouble, 3.0), s"Projectile dipped into terrain at x=$step")
      zNow
    // Height changes smoothly per tile instead of jumping ~1.5 tiles when crossing the wall
    samples.sliding(2).foreach: pair =>
      assert(math.abs(pair(1) - pair(0)) < 0.75, s"Abrupt projectile jump: $samples")
    assertEquals(cache.trackedCount, 1)
    cache.prune(Skirmish80x56.buildInitialState(Scenario.DefaultSeed))
    assertEquals(cache.trackedCount, 0)

  test("ProjectileArcCache clears a two-tile wall smoothly at 6 and 8 tiles without safety-net lift"):
    val map: StaticMap = StaticMap.fromBuilder(16, 6): (x, _) =>
      if x == 7 || x == 8 then Tile.Wall else Tile.Open
    val terrain: TerrainHeight = TerrainHeight.fromMap(map)
    assert(!terrain.isFlat)
    val stepTiles: Double = 0.05
    val concavityEps: Double = 1e-9

    val cases: Vector[(String, Double, Double, Double, Double, Double)] = Vector(
      ("6-tile centered", 5.0, 3.0, 11.0, 3.0, 0.06),
      ("8-tile centered", 4.0, 3.0, 12.0, 3.0, 0.04),
      ("6-tile beside wall", 6.5, 3.0, 12.5, 3.0, 0.10),
      ("8-tile beside wall", 6.5, 3.0, 14.5, 3.0, 0.095),
      ("6-tile unaligned centered", 5.03, 3.0, 11.03, 3.0, 0.06),
      ("8-tile unaligned beside wall", 6.57, 3.0, 14.57, 3.0, 0.10),
      ("6-tile diagonal over wall", 5.4, 1.2, 10.6, 4.2, 0.06),
    )

    cases.zipWithIndex.foreach:
      case ((label, startX, startY, targetX, targetY, maxStepDelta), idx) =>
        val cache: ProjectileArcCache = new ProjectileArcCache()
        val dx: Double = targetX - startX
        val dy: Double = targetY - startY
        val dist: Double = math.hypot(dx, dy)
        val ux: Double = dx / dist
        val uy: Double = dy / dist
        val count: Int = math.floor(dist / stepTiles).toInt
        val samples: Vector[Double] = (0 to count).toVector.map: i =>
          val sx: Double = startX + i * stepTiles * ux
          val sy: Double = startY + i * stepTiles * uy
          val (zNow, _, _, _) =
            cache.sampleArc(rawId = 200 + idx, sx = sx, sy = sy, tx = targetX, ty = targetY, terrain)
          val safetyFloor: Double = terrain.airFloorAt(sx, sy) + ProjectileArcCache.MinTerrainClearance
          assert(
            zNow > safetyFloor,
            s"$label: safety net lifted shell at ($sx, $sy) (zNow=$zNow <= floor=$safetyFloor)",
          )
          zNow

        samples.sliding(2).zipWithIndex.foreach:
          case (pair, stepIdx) =>
            val delta: Double = math.abs(pair(1) - pair(0))
            assert(
              delta < maxStepDelta,
              s"$label: step change $delta >= $maxStepDelta at step $stepIdx",
            )

        // Stationary-target arcs must remain concave everywhere (no upward kink / wall hop)
        var i: Int = 1
        while i < samples.length - 1 do
          val secondDiff: Double = samples(i + 1) - 2.0 * samples(i) + samples(i - 1)
          assert(
            secondDiff <= concavityEps,
            s"$label: upward kink (secondDiff=$secondDiff) at step $i",
          )
          i += 1

    // Open-ground shot on the same non-flat map (scan runs, wall is elsewhere) matches the old sine formula
    val openCache: ProjectileArcCache = new ProjectileArcCache()
    val openStartX: Double = 0.5
    val openTargetX: Double = 5.5
    val openDist: Double = openTargetX - openStartX
    val openPeak: Double = openDist * 0.14
    val openSteps: Int = math.round(openDist / stepTiles).toInt
    (0 to openSteps).foreach: i =>
      val sx: Double = openStartX + i * stepTiles
      val p: Double = (sx - openStartX) / openDist
      val expected: Double = ProjectileArcCache.BaseFlightHeight + math.sin(p * math.Pi) * openPeak
      val (zNow, _, _, _) = openCache.sampleArc(rawId = 300, sx = sx, sy = 3.0, tx = openTargetX, ty = 3.0, terrain)
      assertEqualsDouble(zNow, expected, StrictTol)

  test("ProjectileArcCache recomputes smoothly when a target moves noticeably without jumping"):
    val map: StaticMap = StaticMap.fromBuilder(16, 6): (x, _) =>
      if x == 7 || x == 8 then Tile.Wall else Tile.Open
    val terrain: TerrainHeight = TerrainHeight.fromMap(map)
    val stepTiles: Double = 0.05

    // Continuously moving target across the wall (triggers repeated arc recomputations)
    val movingCache: ProjectileArcCache = new ProjectileArcCache()
    val movingMaxDelta: Double = 0.07
    val movingSamples: Vector[Double] = (0 to 150).toVector.map: i =>
      val sx: Double = 5.0 + i * stepTiles
      val tx: Double = 10.5 + i * 0.015
      val (zNow, _, _, _) = movingCache.sampleArc(rawId = 401, sx = sx, sy = 3.0, tx = tx, ty = 3.0, terrain)
      val safetyFloor: Double = terrain.airFloorAt(sx, 3.0) + ProjectileArcCache.MinTerrainClearance
      assert(zNow > safetyFloor, s"Moving target: safety net lifted shell at x=$sx (zNow=$zNow <= $safetyFloor)")
      zNow
    movingSamples.sliding(2).zipWithIndex.foreach:
      case (pair, stepIdx) =>
        val delta: Double = math.abs(pair(1) - pair(0))
        assert(delta < movingMaxDelta, s"Moving target: height jump $delta >= $movingMaxDelta at step $stepIdx")

    // Target relocates from in front of the wall to behind the wall mid-flight
    val relocateCache: ProjectileArcCache = new ProjectileArcCache()
    val relocateMaxDelta: Double = 0.08
    val relocateSamples: Vector[Double] = (0 to 130).toVector.map: i =>
      val sx: Double = 5.0 + i * stepTiles
      val tx: Double = if i < 20 then 6.5 else 11.5
      val (zNow, _, _, _) = relocateCache.sampleArc(rawId = 402, sx = sx, sy = 3.0, tx = tx, ty = 3.0, terrain)
      val safetyFloor: Double = terrain.airFloorAt(sx, 3.0) + ProjectileArcCache.MinTerrainClearance
      assert(zNow > safetyFloor, s"Relocated target: safety net lifted shell at x=$sx (zNow=$zNow <= $safetyFloor)")
      zNow
    relocateSamples.sliding(2).zipWithIndex.foreach:
      case (pair, stepIdx) =>
        val delta: Double = math.abs(pair(1) - pair(0))
        assert(delta < relocateMaxDelta, s"Relocated target: height jump $delta >= $relocateMaxDelta at step $stepIdx")

  test("TerrainHeight sinks Tile.Water below WaterLevel while keeping adjacent land flat"):
    val map: StaticMap = StaticMap.fromBuilder(8, 8): (x, y) =>
      if x >= 2 && x <= 5 && y >= 2 && y <= 5 then Tile.Water else Tile.Open
    val terrain: TerrainHeight = TerrainHeight.fromMap(map)
    assert(terrain.minHeight < TerrainHeight.WaterLevel)
    assertEqualsDouble(terrain.heightAt(0.5, 0.5), 0.0, StrictTol)
    assertEqualsDouble(terrain.heightAt(2.0, 4.0), 0.0, StrictTol)
    assert(terrain.heightAt(4.0, 4.0) < TerrainHeight.WaterLevel, "Lagoon center must sink below water level")
    assertEqualsDouble(terrain.surfaceHeightAt(4.0, 4.0), TerrainHeight.WaterLevel, StrictTol)
    assert(terrain.airFloorAt(4.0, 4.0) >= 0.0, s"Air units must not dip over water: ${terrain.airFloorAt(4.0, 4.0)}")

  test("Camera dragGround and zoomAt stay anchored over deep water without southward drift"):
    val map: StaticMap = StaticMap.fromBuilder(24, 24): (x, y) =>
      if x >= 4 && x <= 19 && y >= 4 && y <= 19 then Tile.Water else Tile.Open
    val terrain: TerrainHeight = TerrainHeight.fromMap(map)
    val cam: Camera = Camera(12.0, 12.0, Camera.DefaultDistance, viewport)

    // Verify water center is genuinely sunken below WaterLevel
    assert(terrain.heightAt(12.0, 12.0) < TerrainHeight.WaterLevel - 0.5)

    // Zero-motion drag over deep water must leave the camera stationary
    val waterPt: (Double, Double) = cam.worldToScreen(12.0, 12.0, terrain)
    val zeroDragged: Camera = cam.dragGround(waterPt._1, waterPt._2, waterPt._1, waterPt._2, terrain)
    assertEqualsDouble(zeroDragged.focusX, cam.focusX, Tol)
    assertEqualsDouble(zeroDragged.focusY, cam.focusY, Tol)

    // Real drag over deep water keeps the grabbed water surface point under the cursor
    val dropX: Double = waterPt._1 + 90.0
    val dropY: Double = waterPt._2 - 60.0
    val dragged: Camera = cam.dragGround(waterPt._1, waterPt._2, dropX, dropY, terrain)
    val (afterDragX, afterDragY) = dragged.screenToWorld(dropX, dropY, terrain)
    assertEqualsDouble(afterDragX, 12.0, Tol)
    assertEqualsDouble(afterDragY, 12.0, Tol)

    // Zooming over deep water keeps the water surface point anchored under the cursor
    val zoomed: Camera = cam.zoomAt(1.35, waterPt._1, waterPt._2, terrain)
    val (afterZoomX, afterZoomY) = zoomed.screenToWorld(waterPt._1, waterPt._2, terrain)
    assertEqualsDouble(afterZoomX, 12.0, Tol)
    assertEqualsDouble(afterZoomY, 12.0, Tol)

end TerrainHeightSuite
