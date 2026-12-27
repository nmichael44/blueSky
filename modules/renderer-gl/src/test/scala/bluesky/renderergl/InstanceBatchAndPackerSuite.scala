package bluesky.renderergl

import bluesky.core.math.Vec2
import bluesky.core.model.*
import bluesky.core.scenario.Skirmish80x56
import bluesky.core.sim.{ Reducer, WorldDelta }
import bluesky.core.world.VisionGrid
import bluesky.engine.RenderFrame
import bluesky.ui.{ Camera, HeadingCache, ProjectileArcCache, Rotation, SpriteKind, Viewport }
import java.nio.FloatBuffer
import munit.FunSuite
import scala.collection.immutable.IntMap

final class InstanceBatchAndPackerSuite extends FunSuite:
  private inline val Tol = 1e-4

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
      camera = Camera(10.0, 28.0, Camera.DefaultDistance, Viewport(1280.0, 820.0, GlHudRenderer.barHeightFor(820.0))),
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
      camera = Camera(10.0, 28.0, Camera.DefaultDistance, Viewport(1280.0, 820.0, GlHudRenderer.barHeightFor(820.0))),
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

end InstanceBatchAndPackerSuite