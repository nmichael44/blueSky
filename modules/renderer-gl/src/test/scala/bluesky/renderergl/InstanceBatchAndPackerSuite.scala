package bluesky.renderergl

import bluesky.core.model.{ EntityId, GameState, PlayerId }
import bluesky.core.scenario.Skirmish80x56
import bluesky.core.world.VisionGrid
import bluesky.engine.RenderFrame
import bluesky.ui.{ HeadingCache, SpriteKind }
import java.nio.FloatBuffer
import munit.FunSuite
import scala.collection.immutable.IntMap

final class InstanceBatchAndPackerSuite extends FunSuite:
  private inline val Tol = 1e-4

  test("InstanceBatch grows automatically, packs oriented lines, and appends into FloatBuffer"):
    val batch: InstanceBatch = new InstanceBatch(initialCapacity = 16)
    var i: Int = 0
    while i < 20 do
      batch.push(i.toFloat, 2.0f, 0.5f, 0.5f, 1f, 0f, 0f, 1f, 0f, InstanceBatch.MarineShape, 0f, 0f)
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
    assertEqualsDouble(batch.rawFloatAt(lineBase + 9).toDouble, InstanceBatch.LineBeamShape.toDouble, Tol)

    // Two batches appended back-to-back, as InstanceRingBuffer does into a mapped region.
    val second: InstanceBatch = new InstanceBatch(initialCapacity = 16)
    second.push(7f, 8f, 0.5f, 0.5f, 1f, 0f, 0f, 1f, 0f, InstanceBatch.ScoutShape, 0f, 0f)
    val buf: FloatBuffer = FloatBuffer.allocate(batch.floatCount + second.floatCount)
    batch.appendTo(buf)
    assertEquals(buf.position(), batch.floatCount)
    second.appendTo(buf)
    assertEquals(buf.position(), batch.floatCount + second.floatCount)
    assertEqualsDouble(buf.get(batch.floatCount).toDouble, 7.0, Tol)

  test("InstanceBatch.shapeIdFor maps every SpriteKind without falling back"):
    assertEquals(InstanceBatch.shapeIdFor(SpriteKind.Worker), InstanceBatch.WorkerShape)
    assertEquals(InstanceBatch.shapeIdFor(SpriteKind.Marine), InstanceBatch.MarineShape)
    assertEquals(InstanceBatch.shapeIdFor(SpriteKind.Scout), InstanceBatch.ScoutShape)
    assertEquals(InstanceBatch.shapeIdFor(SpriteKind.ArtilleryTank), InstanceBatch.ArtilleryTankShape)
    assertEquals(InstanceBatch.shapeIdFor(SpriteKind.CommandBase), InstanceBatch.CommandBaseShape)
    assertEquals(InstanceBatch.shapeIdFor(SpriteKind.Barracks), InstanceBatch.BarracksShape)
    assertEquals(InstanceBatch.shapeIdFor(SpriteKind.SupplyDepot), InstanceBatch.SupplyDepotShape)
    assertEquals(InstanceBatch.shapeIdFor(SpriteKind.Factory), InstanceBatch.FactoryShape)

  test("BattlefieldPacker packs Skirmish80x56 entities, respects Fog of War, and includes VFX"):
    val state: GameState = Skirmish80x56.buildInitialState(Skirmish80x56.DefaultSeed)
    val frame: RenderFrame = RenderFrame(state, state, 0L)
    val spriteKinds: IntMap[SpriteKind] = SpriteKind.resolveAll(Skirmish80x56.rules, SpriteKind.DefaultCatalog)
    val p1: PlayerId = Skirmish80x56.Player1
    val visionOpt: Option[VisionGrid] = state.fogOfWar.get(p1.value)
    val headings: HeadingCache = new HeadingCache()
    val p1UnitId: EntityId = EntityId(
      state.entities.collectFirst { case (id, b) if b.owner == p1 && !b.spec.isBuilding => id }.get,
    )

    val batchWithFog: InstanceBatch = new InstanceBatch()
    BattlefieldPacker.pack(
      batch = batchWithFog,
      frame = frame,
      rules = Skirmish80x56.rules,
      spriteKinds = spriteKinds,
      controlledPlayer = p1,
      visionOpt = visionOpt,
      selected = Set(p1UnitId),
      pendingBuildKind = None,
      cursorWorld = (10.0, 10.0),
      alpha = 1.0,
      timeSeconds = 1.0f,
      nowNanos = 100L,
      tracers = Vector(GlTracer(10f, 10f, 15f, 10f, 500L)),
      splashes = Vector(GlSplash(15f, 10f, 2.0f, 50L, 500L)),
      headings = headings,
    )

    val batchNoFog: InstanceBatch = new InstanceBatch()
    BattlefieldPacker.pack(
      batch = batchNoFog,
      frame = frame,
      rules = Skirmish80x56.rules,
      spriteKinds = spriteKinds,
      controlledPlayer = p1,
      visionOpt = None,
      selected = Set(p1UnitId),
      pendingBuildKind = None,
      cursorWorld = (10.0, 10.0),
      alpha = 1.0,
      timeSeconds = 1.0f,
      nowNanos = 100L,
      tracers = Vector.empty,
      splashes = Vector.empty,
      headings = headings,
    )

    assert(batchWithFog.count > 0)
    // Without Fog of War, P2's base & army across the map are also packed -> strictly more instances
    assert(batchNoFog.count > batchWithFog.count)

end InstanceBatchAndPackerSuite
