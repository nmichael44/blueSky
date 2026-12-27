package bluesky.renderergl

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.*
import bluesky.core.scenario.Skirmish80x56
import bluesky.core.world.VisionGrid
import bluesky.ui.{ Camera, Minimap, MinimapRect, Viewport }
import munit.FunSuite
import scala.collection.immutable.IntMap

final class MinimapPackerSuite extends FunSuite:
  private inline val Tol = 1e-4
  private inline val PositionTol = 1e-3
  private inline val ReferenceWidth = 1280.0
  private inline val ReferenceHeight = 820.0
  private inline val ExactRefExtentHeight = 880.0
  private inline val LargeWidth = 3840.0
  private inline val LargeHeight = 2160.0
  private inline val SmallWidth = 640.0
  private inline val SmallHeight = 480.0
  private inline val CameraFocusX = 10.0
  private inline val CameraFocusY = 28.0
  private inline val CenterXOffset = 0
  private inline val CenterYOffset = 1
  private inline val HalfWidthOffset = 2
  private inline val HalfHeightOffset = 3
  private inline val ShapeIdOffset = 10
  private inline val MinOutlineEdges = 3
  private inline val TinyBuildingKindId = 999
  private inline val TinyBuildingHp = 100
  private inline val TinyBuildingFootprint = 1
  private inline val TinyBuildingTileX = 12
  private inline val TinyBuildingTileY = 20

  private def packForWindow(
    width: Double,
    height: Double,
    state: GameState,
    visionOpt: Option[VisionGrid],
  ): (MinimapRect, InstanceBatch) =
    val rect: MinimapRect = Minimap.layoutFor(width, height, Skirmish80x56.ArenaWidth, Skirmish80x56.ArenaHeight)
    val cam: Camera =
      Camera(CameraFocusX, CameraFocusY, Camera.DefaultDistance, Viewport(width, height, GlHudRenderer.HudBarHeight))
        .clampedToMap(Skirmish80x56.ArenaWidth, Skirmish80x56.ArenaHeight)
    val batch: InstanceBatch = new InstanceBatch()
    MinimapPacker.pack(batch, rect, cam, state, Skirmish80x56.rules, Skirmish80x56.Player1, visionOpt)
    (rect, batch)
  end packForWindow

  private def blipHalfSize(batch: InstanceBatch, rect: MinimapRect, entity: EntityBase): Double =
    val (expectedX, expectedY) = Minimap.worldToMinimap(
      entity.transform.position.x.toDouble,
      entity.transform.position.y.toDouble,
      rect,
    )
    val matches: Vector[(Float, Float)] = (0 until batch.count).toVector.flatMap: i =>
      val base: Int = i * InstanceBatch.FloatsPerInstance
      val shape: Int = batch.rawFloatAt(base + ShapeIdOffset).toInt
      val cx: Float = batch.rawFloatAt(base + CenterXOffset)
      val cy: Float = batch.rawFloatAt(base + CenterYOffset)
      val near: Boolean =
        shape == InstanceBatch.SolidRectShape &&
          math.abs(cx.toDouble - expectedX) <= PositionTol &&
          math.abs(cy.toDouble - expectedY) <= PositionTol
      if near then Vector((batch.rawFloatAt(base + HalfWidthOffset), batch.rawFloatAt(base + HalfHeightOffset)))
      else Vector.empty
    assertEquals(matches.size, 1, s"expected one blip for ${entity.spec.name} at ($expectedX, $expectedY)")
    val (hw, hh) = matches.head
    assertEqualsDouble(hw.toDouble, hh.toDouble, Tol)
    hw.toDouble
  end blipHalfSize

  private def outlineHalfThicknesses(batch: InstanceBatch): Vector[Double] =
    val thicknesses: Vector[Double] = (0 until batch.count).toVector.flatMap: i =>
      val base: Int = i * InstanceBatch.FloatsPerInstance
      if batch.rawFloatAt(base + ShapeIdOffset).toInt == InstanceBatch.LineBeamShape then
        Vector(batch.rawFloatAt(base + HalfHeightOffset).toDouble)
      else Vector.empty
    assert(thicknesses.size >= MinOutlineEdges, s"expected a closed camera outline, found ${thicknesses.size} edges")
    thicknesses
  end outlineHalfThicknesses

  test("MinimapPacker packs resource blips, visible entities, and camera viewport outline"):
    val state: GameState = Skirmish80x56.buildInitialState(Skirmish80x56.DefaultSeed)
    val p1: PlayerId = Skirmish80x56.Player1
    val visionOpt: Option[VisionGrid] = state.fogOfWar.get(p1.value)
    val rect: MinimapRect = Minimap.layoutFor(1280.0, 820.0, Skirmish80x56.ArenaWidth, Skirmish80x56.ArenaHeight)
    val cam: Camera =
      Camera(10.0, 28.0, Camera.DefaultDistance, Viewport(1280.0, 820.0, GlHudRenderer.HudBarHeight))
        .clampedToMap(Skirmish80x56.ArenaWidth, Skirmish80x56.ArenaHeight)

    val withFog: InstanceBatch = new InstanceBatch()
    MinimapPacker.pack(
      withFog,
      rect,
      cam,
      state,
      Skirmish80x56.rules,
      p1,
      visionOpt,
    )

    val noFog: InstanceBatch = new InstanceBatch()
    MinimapPacker.pack(
      noFog,
      rect,
      cam,
      state,
      Skirmish80x56.rules,
      p1,
      None,
    )

    assert(withFog.count > 0)
    // Without Fog of War, P2's units & buildings across the map are also packed as blips
    assert(noFog.count > withFog.count)
    // A building of P2 that P1 remembers is one more blip
    val buildingId: Int =
      state.entities.collectFirst { case (id, b) if b.owner == Skirmish80x56.Player2 && b.spec.isBuilding => id }.get
    val seen: RememberedBuilding =
      RememberedBuilding(state.entities(buildingId), state.vitals(buildingId), construction = None)
    val remembering: GameState = state.copy(rememberedBuildings = IntMap(p1.value -> IntMap(buildingId -> seen)))
    val withMemory: InstanceBatch = new InstanceBatch()
    MinimapPacker.pack(withMemory, rect, cam, remembering, Skirmish80x56.rules, p1, visionOpt)
    assertEquals(withMemory.count, withFog.count + 1)
    // Last packed instance is always an edge of the camera footprint outline
    val lastShapeIdx: Int = (withFog.count - 1) * InstanceBatch.FloatsPerInstance + ShapeIdOffset
    assertEquals(withFog.rawFloatAt(lastShapeIdx).toInt, InstanceBatch.LineBeamShape)

  test("MinimapPacker scales unit blips, resource blips, and camera outline at 3840x2160"):
    val state: GameState = Skirmish80x56.buildInitialState(Skirmish80x56.DefaultSeed)
    val visionOpt: Option[VisionGrid] = state.fogOfWar.get(Skirmish80x56.Player1.value)
    val resource: EntityBase = state.resources.keysIterator.map(state.entities).next()
    val unit: EntityBase = state.entities.valuesIterator
      .find(e => e.owner == Skirmish80x56.Player1 && !e.spec.isBuilding && !e.spec.isResource)
      .get

    val (refRect, refBatch) = packForWindow(ReferenceWidth, ReferenceHeight, state, visionOpt)
    val (largeRect, largeBatch) = packForWindow(LargeWidth, LargeHeight, state, visionOpt)
    val expectedScale: Double = math.max(largeRect.mapW, largeRect.mapH) / Minimap.ReferenceExtent

    assertEqualsDouble(
      blipHalfSize(largeBatch, largeRect, resource) / blipHalfSize(refBatch, refRect, resource),
      expectedScale,
      Tol,
    )
    assertEqualsDouble(
      blipHalfSize(largeBatch, largeRect, unit) / blipHalfSize(refBatch, refRect, unit),
      expectedScale,
      Tol,
    )

    val refOutline: Vector[Double] = outlineHalfThicknesses(refBatch)
    val largeOutline: Vector[Double] = outlineHalfThicknesses(largeBatch)
    val refThickness: Double = refOutline.head
    refOutline.foreach(t => assertEqualsDouble(t, refThickness, Tol))
    largeOutline.foreach(t => assertEqualsDouble(t / refThickness, expectedScale, Tol))

  test("MinimapPacker keeps normal marker and outline sizes when minimap is smaller than ReferenceExtent"):
    val state: GameState = Skirmish80x56.buildInitialState(Skirmish80x56.DefaultSeed)
    val visionOpt: Option[VisionGrid] = state.fogOfWar.get(Skirmish80x56.Player1.value)
    val resource: EntityBase = state.resources.keysIterator.map(state.entities).next()
    val unit: EntityBase = state.entities.valuesIterator
      .find(e => e.owner == Skirmish80x56.Player1 && !e.spec.isBuilding && !e.spec.isResource)
      .get

    // At 1280x880 the minimap's longer side equals Minimap.ReferenceExtent exactly (uiScale == 1 even unclamped)
    val (refRect, refBatch) = packForWindow(ReferenceWidth, ExactRefExtentHeight, state, visionOpt)
    val (smallRect, smallBatch) = packForWindow(SmallWidth, SmallHeight, state, visionOpt)
    assertEqualsDouble(math.max(refRect.mapW, refRect.mapH), Minimap.ReferenceExtent, Tol)
    assert(math.max(smallRect.mapW, smallRect.mapH) < Minimap.ReferenceExtent)

    assertEqualsDouble(
      blipHalfSize(smallBatch, smallRect, resource) / blipHalfSize(refBatch, refRect, resource),
      1.0,
      Tol,
    )
    assertEqualsDouble(
      blipHalfSize(smallBatch, smallRect, unit) / blipHalfSize(refBatch, refRect, unit),
      1.0,
      Tol,
    )

    val refThickness: Double = outlineHalfThicknesses(refBatch).head
    outlineHalfThicknesses(smallBatch).foreach(t => assertEqualsDouble(t / refThickness, 1.0, Tol))

  test("MinimapPacker draws buildings at footprint size and clamps tiny buildings to scaled minimum"):
    val baseState: GameState = Skirmish80x56.buildInitialState(Skirmish80x56.DefaultSeed)
    val visionOpt: Option[VisionGrid] = baseState.fogOfWar.get(Skirmish80x56.Player1.value)
    val commandBase: EntityBase = baseState.entities.valuesIterator
      .find(e => e.owner == Skirmish80x56.Player1 && e.spec.kind == UnitKinds.CommandBase)
      .get

    // No standard building on 80x56 falls below MinBuildingHalfPx, so construct a 1x1 building kind
    val tinySpec: UnitSpec = UnitSpec(
      kind = UnitKindId(TinyBuildingKindId),
      name = "Tiny Turret",
      maxHp = Fixed.fromInt(TinyBuildingHp),
      moveSpeed = Fixed.Zero,
      radius = Fixed.Half,
      supplyCost = 0,
      layer = MovementLayer.Ground,
      footprintTiles = TinyBuildingFootprint,
    )
    val tinyBuilding: EntityBase = EntityBase(
      spec = tinySpec,
      owner = Skirmish80x56.Player1,
      transform = Transform(
        position = Vec2.fromInts(TinyBuildingTileX, TinyBuildingTileY),
        facing = Fixed.Zero,
        radius = tinySpec.radius,
      ),
    )
    val state: GameState = baseState.copy(
      entities = baseState.entities.updated(baseState.nextEntityId.value, tinyBuilding),
    )

    val (refRect, refBatch) = packForWindow(ReferenceWidth, ExactRefExtentHeight, state, visionOpt)
    val (largeRect, largeBatch) = packForWindow(LargeWidth, LargeHeight, state, visionOpt)
    val (smallRect, smallBatch) = packForWindow(SmallWidth, SmallHeight, state, visionOpt)
    val expectedLargeScale: Double = math.max(largeRect.mapW, largeRect.mapH) / Minimap.ReferenceExtent

    // Large building (4x4 Command Base) matches its exact footprint half-size at all window sizes
    val baseTiles: Double = commandBase.spec.footprintTiles.toDouble
    assertEqualsDouble(blipHalfSize(refBatch, refRect, commandBase), baseTiles * refRect.pxPerTile * 0.5, Tol)
    assertEqualsDouble(blipHalfSize(largeBatch, largeRect, commandBase), baseTiles * largeRect.pxPerTile * 0.5, Tol)
    assertEqualsDouble(blipHalfSize(smallBatch, smallRect, commandBase), baseTiles * smallRect.pxPerTile * 0.5, Tol)

    // Tiny 1x1 building hits MinBuildingHalfPx at all three sizes and scales with uiScale (clamped at 1)
    val tinyTiles: Double = tinyBuilding.spec.footprintTiles.toDouble
    val tinyRefHalf: Double = blipHalfSize(refBatch, refRect, tinyBuilding)
    val tinyLargeHalf: Double = blipHalfSize(largeBatch, largeRect, tinyBuilding)
    val tinySmallHalf: Double = blipHalfSize(smallBatch, smallRect, tinyBuilding)

    assert(tinyRefHalf > tinyTiles * refRect.pxPerTile * 0.5)
    assert(tinyLargeHalf > tinyTiles * largeRect.pxPerTile * 0.5)
    assert(tinySmallHalf > tinyTiles * smallRect.pxPerTile * 0.5)
    assertEqualsDouble(tinyLargeHalf / tinyRefHalf, expectedLargeScale, Tol)
    assertEqualsDouble(tinySmallHalf / tinyRefHalf, 1.0, Tol)

end MinimapPackerSuite
