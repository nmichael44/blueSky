package bluesky.renderergl

import bluesky.core.model.{ GameState, PlayerId, RememberedBuilding }
import bluesky.core.scenario.Skirmish80x56
import bluesky.core.world.VisionGrid
import bluesky.ui.{ Camera, Minimap, MinimapRect, Viewport }
import munit.FunSuite
import scala.collection.immutable.IntMap

final class MinimapPackerSuite extends FunSuite:

  test("MinimapPacker packs resource blips, visible entities, and camera viewport outline"):
    val state: GameState = Skirmish80x56.buildInitialState(Skirmish80x56.DefaultSeed)
    val p1: PlayerId = Skirmish80x56.Player1
    val visionOpt: Option[VisionGrid] = state.fogOfWar.get(p1.value)
    val rect: MinimapRect = Minimap.layoutFor(1280.0, 820.0, Skirmish80x56.ArenaWidth, Skirmish80x56.ArenaHeight)
    val cam: Camera =
      Camera(10.0, 28.0, Camera.DefaultDistance, Viewport(1280.0, 820.0, GlHudRenderer.barHeightFor(820.0)))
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
    val lastShapeIdx: Int = (withFog.count - 1) * InstanceBatch.FloatsPerInstance + 10
    assertEquals(withFog.rawFloatAt(lastShapeIdx).toInt, InstanceBatch.LineBeamShape)

end MinimapPackerSuite
