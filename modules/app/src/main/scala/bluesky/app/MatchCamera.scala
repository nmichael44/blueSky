package bluesky.app

import bluesky.core.math.Vec2
import bluesky.core.model.PlayerId
import bluesky.core.scenario.Scenario
import bluesky.renderergl.{ GlClient, GlHudRenderer }
import bluesky.ui.{ Camera, TerrainHeight, Viewport }

/** Opening camera placement shared by local and networked matches. */
object MatchCamera:
  val InitialViewport: Viewport =
    Viewport(
      GlClient.InitialWidth.toDouble,
      GlClient.InitialHeight.toDouble,
      GlHudRenderer.barHeightFor(GlClient.InitialHeight.toDouble),
    )

  /** Places a player's opening camera over their home base, zoomed out as far as the map allows. */
  def forPlayer(scenario: Scenario, playerId: PlayerId): Camera =
    val focus: Vec2 = scenario.homeBaseFor(playerId)
    val maxTerrainZ: Double = TerrainHeight.fromMap(scenario.rules.map).maxHeight
    Camera(focus.x.toDouble, focus.y.toDouble, Camera.MaxDistance, InitialViewport)
      .clampedToMap(scenario.rules.map.width, scenario.rules.map.height, maxTerrainZ)
  end forPlayer
end MatchCamera
