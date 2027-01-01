package bluesky.renderergl

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.*
import bluesky.core.scenario.Skirmish80x56
import bluesky.core.sim.{ Reducer, WorldDelta }
import bluesky.core.world.VisionGrid
import bluesky.engine.RenderFrame
import bluesky.ui.{ Camera, HeadingCache, ProjectileArcCache, Rotation, SpriteKind, TerrainHeight, Viewport }
import java.nio.FloatBuffer
import munit.FunSuite
import scala.collection.immutable.IntMap

final class InstanceBatchAndPackerSuite extends FunSuite:
  private inline val Tol = 1e-4
  private inline val BarTol = 1e-3

  private final case class BarMetrics(
    centerY: Double,
    halfWidth: Double,
    halfHeight: Double,
    borderX: Double,
    borderY: Double,
  )

  test("InstanceBatch grows automatically, packs oriented lines, and appends into FloatBuffer"):
    val batch: InstanceBatch = new InstanceBatch(initialCapacity = 16)
    var i: Int = 0
    while i < 20 do
      batch.push(i.toFloat, 2.0f, 0.5f, 0.5f, 1f, 0f, 0f, 1f, 0f, InstanceBatch.RingShape, 0f, 0f)
      i += 1
    assertEquals(batch.count, 20)
    assert(batch.capacity >= 32)

    batch.pushLine(0.0f, 0.0f, 3.0f, 4.0f, 0.2f, 1f, 1f, 0f, 1f, 1f, 0f)
    assertEquals(batch.count, 21)
    val lineBase: Int = 20 * InstanceBatch.FloatsPerInstance
    assertEqualsDouble(batch.rawFloatAt(lineBase).toDouble, 1.5, Tol)
    assertEqualsDouble(batch.rawFloatAt(lineBase + 1).toDouble, 2.0, Tol)
    assertEqualsDouble(batch.rawFloatAt(lineBase + 2).toDouble, 2.5, Tol)
    assertEqualsDouble(batch.rawFloatAt(lineBase + 3).toDouble, 0.1, Tol)
    assertEqualsDouble(batch.rawFloatAt(lineBase + 8).toDouble, 0.6, Tol)
    assertEqualsDouble(batch.rawFloatAt(lineBase + 9).toDouble, 0.8, Tol)
    assertEqualsDouble(batch.rawFloatAt(lineBase + 10).toDouble, InstanceBatch.LineBeamShape.toDouble, Tol)

    // Two batches appended back-to-back, as InstanceRingBuffer does into a mapped region.
    val second: InstanceBatch = new InstanceBatch(initialCapacity = 16)
    second.push(7f, 8f, 0.5f, 0.5f, 1f, 0f, 0f, 1f, 0f, InstanceBatch.RingShape, 0f, 0f)
    val buf: FloatBuffer = FloatBuffer.allocate(batch.floatCount + second.floatCount)
    batch.appendTo(buf)
    assertEquals(buf.position(), batch.floatCount)
    second.appendTo(buf)
    assertEquals(buf.position(), batch.floatCount + second.floatCount)
    assertEqualsDouble(buf.get(batch.floatCount).toDouble, 7.0, Tol)

  test("rotations are packed as cosine and sine"):
    val quarterTurn: Float = (math.Pi / 2.0).toFloat
    val sprites: InstanceBatch = new InstanceBatch()
    sprites.push(0f, 0f, 1f, 1f, 1f, 1f, 1f, 1f, 0f, InstanceBatch.RingShape, 0f, 0f)
    sprites.push(0f, 0f, 1f, 1f, 1f, 1f, 1f, 1f, quarterTurn, InstanceBatch.RingShape, 0f, 0f)
    val second: Int = InstanceBatch.FloatsPerInstance
    val turns: Vector[Float] = Vector(8, 9, second + 8, second + 9).map(sprites.rawFloatAt)
    turns
      .zip(Vector(1.0, 0.0, 0.0, 1.0))
      .foreach((actual, expected) => assertEqualsDouble(actual.toDouble, expected, Tol))

    val models: ModelBatches = new ModelBatches()
    val black: TeamColor = TeamColor(0f, 0f, 0f)
    models.push(ModelLibrary.Marine, 0f, 0f, 0f, 1f, black, 1f, Rotation(0f, 1f), Rotation(0f, -1f), 0.5f)
    val packedModel: Vector[Float] = (8 to 12).toVector.map(models.batchFor(ModelLibrary.Marine).rawFloatAt)
    packedModel
      .zip(Vector(0.0, 1.0, 0.0, -1.0, 0.5))
      .foreach((actual, expected) => assertEqualsDouble(actual.toDouble, expected, Tol))

  /** Ground, model and overlay batches for the skirmish start with one of player 1's units selected. */
  private def packed(
    visionOpt: Option[VisionGrid],
    tracers: Vector[GlTracer],
    state: GameState = Skirmish80x56.buildInitialState(Skirmish80x56.DefaultSeed),
  ): (InstanceBatch, ModelBatches, InstanceBatch) =
    val p1: PlayerId = Skirmish80x56.Player1
    val p1UnitId: EntityId = EntityId(
      state.entities.collectFirst { case (id, b) if b.owner == p1 && !b.spec.isBuilding => id }.get,
    )
    val ground: InstanceBatch = new InstanceBatch()
    val models: ModelBatches = new ModelBatches()
    val overlay: InstanceBatch = new InstanceBatch()
    BattlefieldPacker.pack(
      ground = ground,
      models = models,
      overlay = overlay,
      camera = Camera(10.0, 28.0, Camera.DefaultDistance, Viewport(1280.0, 820.0, 40.0)),
      frame = RenderFrame(state, state, 0L),
      rules = Skirmish80x56.rules,
      spriteKinds = SpriteKind.resolveAll(Skirmish80x56.rules, SpriteKind.DefaultCatalog),
      controlledPlayer = p1,
      visionOpt = visionOpt,
      selected = Set(p1UnitId),
      pendingBuildKind = None,
      cursorWorld = (10.0, 10.0),
      alpha = 1.0,
      timeSeconds = 1.0f,
      nowNanos = 100L,
      tracers = tracers,
      splashes = Vector.empty,
      headings = new HeadingCache(),
      projectileArcs = new ProjectileArcCache(),
    )
    (ground, models, overlay)
  end packed

  test("BattlefieldPacker packs one model per visible entity and hides enemies in the Fog of War"):
    val state: GameState = Skirmish80x56.buildInitialState(Skirmish80x56.DefaultSeed)
    val (ground, noFog, _) = packed(None, Vector.empty)
    assertEquals(noFog.totalCount, state.entities.size)
    assert(ground.count > 0, "the selected unit has a ring")

    val (_, withFog, _) = packed(state.fogOfWar.get(Skirmish80x56.Player1.value), Vector.empty)
    assert(withFog.totalCount < noFog.totalCount)
    assert(withFog.totalCount > 0)

  test("BattlefieldPacker draws a remembered refinery on its geyser as last seen, but only in the Fog of War"):
    val p1: PlayerId = Skirmish80x56.Player1
    val initial: GameState = Skirmish80x56.buildInitialState(Skirmish80x56.DefaultSeed)
    val vision: Option[VisionGrid] = initial.fogOfWar.get(p1.value)
    val geyserAt: Vec2 = initial.resources
      .collectFirst:
        case (id, node)
            if node.kind == ResourceKind.Gas &&
              !vision.get.isPositionVisible(initial.entities(id).transform.position) =>
          initial.entities(id).transform.position
      .get
    val refineryId: Int = initial.nextEntityId.value
    val spawn: WorldDelta = WorldDelta.SpawnEntity(UnitKinds.Refinery, Skirmish80x56.Player2, geyserAt)
    val hidden: GameState = Reducer.applyDeltas(initial, Vector(spawn), Skirmish80x56.rules)._1
    val seen: RememberedBuilding =
      RememberedBuilding(hidden.entities(refineryId), hidden.vitals(refineryId), construction = None)
    val unfinished: RememberedBuilding =
      seen.copy(construction = Some(ConstructionState(30, 60, TileCoord(0, 0), builderId = None)))
    def remembering(state: GameState, building: RememberedBuilding): GameState =
      state.copy(rememberedBuildings = IntMap(p1.value -> IntMap(refineryId -> building)))
    end remembering
    def drawn(state: GameState, visionOpt: Option[VisionGrid]): (Int, Int) =
      val (_, models, _) = packed(visionOpt, Vector.empty, state)
      (models.batchFor(ModelLibrary.Refinery).count, models.batchFor(ModelLibrary.GasGeyser).count)
    end drawn

    val geysers: Int = initial.resources.values.count(_.kind == ResourceKind.Gas)
    assertEquals(drawn(hidden, vision), (0, geysers))
    // `initial` has no refinery: the remembered one was destroyed out of sight.
    Vector(hidden, initial).foreach: state =>
      assertEquals(drawn(remembering(state, seen), vision), (1, geysers - 1))
      assertEquals(drawn(remembering(state, unfinished), vision), (1, geysers))
    assertEquals(drawn(remembering(initial, seen), None), (0, geysers))

  test("BattlefieldPacker draws shots as screen-space lines"):
    val (_, _, without) = packed(None, Vector.empty)
    val (_, _, withShot) = packed(None, Vector(GlTracer(10f, 28f, 0.5f, 15f, 28f, 0.5f, 500L)))
    assertEquals(withShot.count, without.count + 1)

  test("BattlefieldPacker places models on elevated terrain height"):
    val state: GameState = Skirmish80x56.buildInitialState(Skirmish80x56.DefaultSeed)
    val terrain: bluesky.ui.TerrainHeight = bluesky.ui.TerrainHeight.fromMap(Skirmish80x56.rules.map)
    val ground: InstanceBatch = new InstanceBatch()
    val models: ModelBatches = new ModelBatches()
    val overlay: InstanceBatch = new InstanceBatch()
    BattlefieldPacker.pack(
      ground = ground,
      models = models,
      overlay = overlay,
      camera = Camera(10.0, 28.0, Camera.DefaultDistance, Viewport(1280.0, 820.0, 40.0)),
      frame = RenderFrame(state, state, 0L),
      rules = Skirmish80x56.rules,
      spriteKinds = SpriteKind.resolveAll(Skirmish80x56.rules, SpriteKind.DefaultCatalog),
      controlledPlayer = Skirmish80x56.Player1,
      visionOpt = None,
      selected = Set.empty,
      pendingBuildKind = None,
      cursorWorld = (10.0, 10.0),
      alpha = 1.0,
      timeSeconds = 1.0f,
      nowNanos = 100L,
      tracers = Vector.empty,
      splashes = Vector.empty,
      headings = new HeadingCache(),
      terrain = terrain,
      projectileArcs = new ProjectileArcCache(),
    )
    // Player 1's Command Base sits on the elevation-1 plateau at z = ElevationStepHeight
    val baseZ: Float = models.batchFor(ModelLibrary.CommandBase).rawFloatAt(2)
    assertEqualsDouble(baseZ.toDouble, bluesky.ui.TerrainHeight.ElevationStepHeight, Tol)

  private def packOverlay(state: GameState, selected: Set[EntityId], camera: Camera): InstanceBatch =
    val ground: InstanceBatch = new InstanceBatch()
    val models: ModelBatches = new ModelBatches()
    val overlay: InstanceBatch = new InstanceBatch()
    BattlefieldPacker.pack(
      ground = ground,
      models = models,
      overlay = overlay,
      camera = camera,
      frame = RenderFrame(state, state, 0L),
      rules = Skirmish80x56.rules,
      spriteKinds = SpriteKind.resolveAll(Skirmish80x56.rules, SpriteKind.DefaultCatalog),
      controlledPlayer = Skirmish80x56.Player1,
      visionOpt = None,
      selected = selected,
      pendingBuildKind = None,
      cursorWorld = (10.0, 10.0),
      alpha = 1.0,
      timeSeconds = 1.0f,
      nowNanos = 100L,
      tracers = Vector.empty,
      splashes = Vector.empty,
      headings = new HeadingCache(),
      projectileArcs = new ProjectileArcCache(),
    )
    overlay
  end packOverlay

  private def readBar(overlay: InstanceBatch, firstInstance: Int): BarMetrics =
    val borderBase: Int = firstInstance * InstanceBatch.FloatsPerInstance
    val fillBase: Int = (firstInstance + 1) * InstanceBatch.FloatsPerInstance
    val borderHw: Double = overlay.rawFloatAt(borderBase + 2).toDouble
    val borderHh: Double = overlay.rawFloatAt(borderBase + 3).toDouble
    val fillCy: Double = overlay.rawFloatAt(fillBase + 1).toDouble
    val fillHw: Double = overlay.rawFloatAt(fillBase + 2).toDouble
    val fillHh: Double = overlay.rawFloatAt(fillBase + 3).toDouble
    BarMetrics(
      centerY = fillCy,
      halfWidth = fillHw,
      halfHeight = fillHh,
      borderX = borderHw - fillHw,
      borderY = borderHh - fillHh,
    )
  end readBar

  private def stateWithProducingBase(): (GameState, EntityId, EntityId) =
    val p1: PlayerId = Skirmish80x56.Player1
    val initial: GameState = Skirmish80x56.buildInitialState(Skirmish80x56.DefaultSeed)
    val unitId: EntityId = EntityId(
      initial.entities.collectFirst {
        case (id, b) if b.owner == p1 && !b.spec.isBuilding && b.spec.layer == MovementLayer.Ground => id
      }.get,
    )
    val baseId: EntityId = EntityId(
      initial.entities.collectFirst { case (id, b) if b.owner == p1 && b.kind == UnitKinds.CommandBase => id }.get,
    )
    val producing: GameState = initial.copy(
      producers = initial.producers.updated(
        baseId.value,
        ProductionQueue(Vector(ProductionItem(UnitKinds.Worker, ticksRemaining = 30, totalTicks = 60)), None),
      ),
    )
    (producing, unitId, baseId)
  end stateWithProducingBase

  test("BattlefieldPacker scales bar width, thickness, border and row spacing from 1080p to 4K"):
    val (producing, unitId, baseId) = stateWithProducingBase()
    val initial: GameState = Skirmish80x56.buildInitialState(Skirmish80x56.DefaultSeed)
    val hd: Camera = Camera(10.0, 28.0, Camera.DefaultDistance, Viewport(1920.0, 1080.0, 40.0))
    val uhd: Camera = Camera(10.0, 28.0, Camera.DefaultDistance, Viewport(3840.0, 2160.0, 40.0))

    val hdUnitOverlay: InstanceBatch = packOverlay(initial, Set(unitId), hd)
    val uhdUnitOverlay: InstanceBatch = packOverlay(initial, Set(unitId), uhd)
    assertEquals(hdUnitOverlay.count, 2)
    assertEquals(uhdUnitOverlay.count, 2)
    val hdUnit: BarMetrics = readBar(hdUnitOverlay, 0)
    val uhdUnit: BarMetrics = readBar(uhdUnitOverlay, 0)
    assertEqualsDouble(uhdUnit.halfWidth, hdUnit.halfWidth * 2.0, BarTol)
    assertEqualsDouble(uhdUnit.halfHeight, hdUnit.halfHeight * 2.0, BarTol)
    assertEqualsDouble(uhdUnit.borderX, hdUnit.borderX * 2.0, BarTol)
    assertEqualsDouble(uhdUnit.borderY, hdUnit.borderY * 2.0, BarTol)

    val hdBaseOverlay: InstanceBatch = packOverlay(producing, Set(baseId), hd)
    val uhdBaseOverlay: InstanceBatch = packOverlay(producing, Set(baseId), uhd)
    assertEquals(hdBaseOverlay.count, 4)
    assertEquals(uhdBaseOverlay.count, 4)
    val hdHealth: BarMetrics = readBar(hdBaseOverlay, 0)
    val hdProd: BarMetrics = readBar(hdBaseOverlay, 2)
    val uhdHealth: BarMetrics = readBar(uhdBaseOverlay, 0)
    val uhdProd: BarMetrics = readBar(uhdBaseOverlay, 2)
    assertEqualsDouble(uhdHealth.halfWidth, hdHealth.halfWidth * 2.0, BarTol)
    assertEqualsDouble(uhdHealth.halfHeight, hdHealth.halfHeight * 2.0, BarTol)
    assertEqualsDouble(uhdHealth.borderX, hdHealth.borderX * 2.0, BarTol)
    assertEqualsDouble(uhdHealth.borderY, hdHealth.borderY * 2.0, BarTol)
    assertEqualsDouble(uhdProd.halfHeight, hdProd.halfHeight * 2.0, BarTol)
    assertEqualsDouble(uhdProd.borderY, hdProd.borderY * 2.0, BarTol)
    assertEqualsDouble(uhdProd.centerY - uhdHealth.centerY, (hdProd.centerY - hdHealth.centerY) * 2.0, BarTol)
    assertEqualsDouble(GlHudRenderer.saturationBadgeOffsetPx(1080.0).toDouble, 16.0, BarTol)
    assertEqualsDouble(GlHudRenderer.saturationBadgeOffsetPx(2160.0).toDouble, 19.6, BarTol)

  test("BattlefieldPacker keeps 1080p bar thickness, border and row spacing in smaller windows"):
    val (producing, _, baseId) = stateWithProducingBase()
    val small: Camera = Camera(10.0, 28.0, Camera.DefaultDistance, Viewport(1280.0, 720.0, 40.0))
    val hd: Camera = Camera(10.0, 28.0, Camera.DefaultDistance, Viewport(1920.0, 1080.0, 40.0))

    val smallOverlay: InstanceBatch = packOverlay(producing, Set(baseId), small)
    val hdOverlay: InstanceBatch = packOverlay(producing, Set(baseId), hd)
    val smallHealth: BarMetrics = readBar(smallOverlay, 0)
    val smallProd: BarMetrics = readBar(smallOverlay, 2)
    val hdHealth: BarMetrics = readBar(hdOverlay, 0)
    val hdProd: BarMetrics = readBar(hdOverlay, 2)
    assert(smallHealth.halfWidth < hdHealth.halfWidth)
    assertEqualsDouble(smallHealth.halfHeight, hdHealth.halfHeight, BarTol)
    assertEqualsDouble(smallHealth.borderX, hdHealth.borderX, BarTol)
    assertEqualsDouble(smallHealth.borderY, hdHealth.borderY, BarTol)
    assertEqualsDouble(smallProd.halfHeight, hdProd.halfHeight, BarTol)
    assertEqualsDouble(smallProd.borderY, hdProd.borderY, BarTol)
    assertEqualsDouble(smallProd.centerY - smallHealth.centerY, hdProd.centerY - hdHealth.centerY, BarTol)
    assertEqualsDouble(GlHudRenderer.saturationBadgeOffsetPx(720.0).toDouble, 16.0, BarTol)

  test("BattlefieldPacker keeps bar thickness, border and row spacing unchanged when zooming"):
    val (producing, _, baseId) = stateWithProducingBase()
    val zoomedOut: Camera = Camera(10.0, 28.0, Camera.MaxDistance, Viewport(3840.0, 2160.0, 40.0))
    val zoomedIn: Camera = Camera(10.0, 28.0, Camera.MinDistance, Viewport(3840.0, 2160.0, 40.0))

    val outOverlay: InstanceBatch = packOverlay(producing, Set(baseId), zoomedOut)
    val inOverlay: InstanceBatch = packOverlay(producing, Set(baseId), zoomedIn)
    val outHealth: BarMetrics = readBar(outOverlay, 0)
    val outProd: BarMetrics = readBar(outOverlay, 2)
    val inHealth: BarMetrics = readBar(inOverlay, 0)
    val inProd: BarMetrics = readBar(inOverlay, 2)
    assert(inHealth.halfWidth > outHealth.halfWidth)
    assertEqualsDouble(inHealth.halfHeight, outHealth.halfHeight, BarTol)
    assertEqualsDouble(inHealth.borderX, outHealth.borderX, BarTol)
    assertEqualsDouble(inHealth.borderY, outHealth.borderY, BarTol)
    assertEqualsDouble(inProd.halfHeight, outProd.halfHeight, BarTol)
    assertEqualsDouble(inProd.borderY, outProd.borderY, BarTol)
    assertEqualsDouble(inProd.centerY - inHealth.centerY, outProd.centerY - outHealth.centerY, BarTol)

  test("BattlefieldPacker draws a shell fired in the fog identically to one visible all the way"):
    val initial: GameState = Skirmish80x56.buildInitialState(Skirmish80x56.DefaultSeed)
    val p1: PlayerId = Skirmish80x56.Player1
    val vision: VisionGrid = initial.fogOfWar(p1.value)
    val terrain: TerrainHeight = TerrainHeight.fromMap(Skirmish80x56.rules.map)
    val camera: Camera = Camera(20.0, 28.0, Camera.DefaultDistance, Viewport(1280.0, 820.0, 40.0))
    val spriteKinds: IntMap[SpriteKind] = SpriteKind.resolveAll(Skirmish80x56.rules, SpriteKind.DefaultCatalog)

    val launchPos: Vec2 = Vec2.fromInts(36, 28)
    val visiblePos: Vec2 = Vec2.fromInts(18, 28)
    val targetPos: Vec2 = Vec2.fromInts(10, 28)
    assert(!vision.isPositionVisible(launchPos), "launch point must start in the fog")
    assert(vision.isPositionVisible(visiblePos), "mid-flight point must be visible")

    val shellId: EntityId = EntityId(777)
    val launched: Projectile = Projectile(
      id = shellId,
      owner = Skirmish80x56.Player2,
      position = launchPos,
      targetPos = targetPos,
      targetId = None,
      speed = Fixed.One,
      damage = Fixed.fromInt(20),
      splashRadius = Fixed.One,
    )
    val stateAtLaunch: GameState = initial.copy(projectiles = IntMap(shellId.value -> launched))
    val stateMidFlight: GameState =
      initial.copy(projectiles = IntMap(shellId.value -> launched.copy(position = visiblePos)))

    def packProjectiles(
      state: GameState,
      visionOpt: Option[VisionGrid],
      arcs: ProjectileArcCache,
    ): Vector[Vector[Float]] =
      val ground: InstanceBatch = new InstanceBatch()
      val models: ModelBatches = new ModelBatches()
      val overlay: InstanceBatch = new InstanceBatch()
      BattlefieldPacker.pack(
        ground = ground,
        models = models,
        overlay = overlay,
        camera = camera,
        frame = RenderFrame(state, state, 0L),
        rules = Skirmish80x56.rules,
        spriteKinds = spriteKinds,
        controlledPlayer = p1,
        visionOpt = visionOpt,
        selected = Set.empty,
        pendingBuildKind = None,
        cursorWorld = (20.0, 28.0),
        alpha = 1.0,
        timeSeconds = 1.0f,
        nowNanos = 100L,
        tracers = Vector.empty,
        splashes = Vector.empty,
        headings = new HeadingCache(),
        terrain = terrain,
        projectileArcs = arcs,
      )
      val stride: Int = InstanceBatch.FloatsPerInstance
      (0 until overlay.count).toVector.collect:
        case idx if overlay.rawFloatAt(idx * stride + 10) == InstanceBatch.ProjectileShape =>
          Vector.tabulate(stride)(f => overlay.rawFloatAt(idx * stride + f))
    end packProjectiles

    // Shell starts in fog (not drawn yet, but launch recorded), then enters vision
    val fogArcs: ProjectileArcCache = new ProjectileArcCache()
    assertEquals(packProjectiles(stateAtLaunch, Some(vision), fogArcs), Vector.empty)
    assertEquals(fogArcs.trackedCount, 1)
    val drawnAfterFog: Vector[Vector[Float]] = packProjectiles(stateMidFlight, Some(vision), fogArcs)
    assertEquals(drawnAfterFog.size, 1)

    // Same shell visible all the way
    val visibleArcs: ProjectileArcCache = new ProjectileArcCache()
    assertEquals(packProjectiles(stateAtLaunch, None, visibleArcs).size, 1)
    val drawnAllTheWay: Vector[Vector[Float]] = packProjectiles(stateMidFlight, None, visibleArcs)
    assertEquals(drawnAllTheWay.size, 1)

    // Packed screen position, size, color, rotation, and shape match identically
    assertEquals(drawnAfterFog.head, drawnAllTheWay.head)

    // Sanity check: without recording the launch in fog, the shell would be drawn at a different height
    val freshArcs: ProjectileArcCache = new ProjectileArcCache()
    val drawnWithoutLaunch: Vector[Vector[Float]] = packProjectiles(stateMidFlight, Some(vision), freshArcs)
    assertEquals(drawnWithoutLaunch.size, 1)
    assert(math.abs(drawnAfterFog.head(1) - drawnWithoutLaunch.head(1)) > 1.0f)

end InstanceBatchAndPackerSuite
