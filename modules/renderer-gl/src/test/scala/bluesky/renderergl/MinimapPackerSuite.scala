package bluesky.renderergl

import bluesky.core.model.{ GameState, PlayerId }
import bluesky.core.scenario.Skirmish80x56
import bluesky.core.world.VisionGrid
import bluesky.ui.{ Camera, Minimap, MinimapRect }
import munit.FunSuite

final class MinimapPackerSuite extends FunSuite:

  test("MinimapPacker packs resource blips, visible entities, and camera viewport outline"):
    val state: GameState = Skirmish80x56.buildInitialState(Skirmish80x56.DefaultSeed)
    val p1: PlayerId = Skirmish80x56.Player1
    val visionOpt: Option[VisionGrid] = state.fogOfWar.get(p1.value)
    val rect: MinimapRect = Minimap.layoutFor(1280.0, 820.0, Skirmish80x56.ArenaWidth, Skirmish80x56.ArenaHeight)
    val cam: Camera = Camera.centeredOn(
      focusX = 10.0,
      focusY = 28.0,
      mapWidth = Skirmish80x56.ArenaWidth,
      mapHeight = Skirmish80x56.ArenaHeight,
      viewportWidth = 1280.0,
      viewportHeight = 820.0,
      topInsetPx = GlHudRenderer.HudBarHeight,
    )

    val withFog: InstanceBatch = new InstanceBatch()
    MinimapPacker.pack(
      withFog,
      rect,
      1280.0,
      820.0,
      GlHudRenderer.HudBarHeight,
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
      1280.0,
      820.0,
      GlHudRenderer.HudBarHeight,
      cam,
      state,
      Skirmish80x56.rules,
      p1,
      None,
    )

    assert(withFog.count > 0)
    // Without Fog of War, P2's units & buildings across the map are also packed as blips
    assert(noFog.count > withFog.count)
    // Last packed instance is always the camera viewport HollowRect outline
    val lastShapeIdx: Int = (withFog.count - 1) * InstanceBatch.FloatsPerInstance + 9
    assertEquals(withFog.rawFloatAt(lastShapeIdx).toInt, InstanceBatch.HollowRectShape)

end MinimapPackerSuite
