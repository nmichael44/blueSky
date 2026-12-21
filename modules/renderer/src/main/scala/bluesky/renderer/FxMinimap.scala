package bluesky.renderer

import bluesky.core.model.{ GameRules, GameState, PlayerId, ResourceKind }
import bluesky.core.world.{ StaticMap, VisionGrid }
import bluesky.ui.{ Camera, Minimap, MinimapRect }
import javafx.scene.canvas.GraphicsContext
import javafx.scene.paint.Color

/** JavaFX Canvas renderer for the bottom-left tactical minimap. */
object FxMinimap:
  private inline val UnitBlipRadius = 2.0
  private inline val ResourceBlipSize = 2.5
  private inline val MinBuildingBlipPx = 3.5
  private inline val FrameRadius = 6.0
  private inline val FrameStrokeWidth = 1.5
  private inline val ViewportStrokeWidth = 1.4
  private inline val MinViewportRectPx = 2.0

  private val PanelBgColor: Color = Color.rgb(10, 14, 20, 0.9)
  private val PanelBorderColor: Color = Color.rgb(72, 92, 120, 0.92)
  private val MineralBlipColor: Color = Color.rgb(85, 232, 255)
  private val GasBlipColor: Color = Color.rgb(95, 245, 145)
  private val Player1Color: Color = Color.rgb(64, 196, 255)
  private val Player2Color: Color = Color.rgb(255, 92, 92)
  private val NeutralColor: Color = Color.rgb(210, 210, 120)
  private val ViewportRectColor: Color = Color.rgb(245, 250, 255, 0.92)

  /** Renders the minimap using pre-baked terrain & tick-cached Fog textures (2 GPU blits + dynamic blips). */
  def draw(
    gc: GraphicsContext,
    rect: MinimapRect,
    canvasWidth: Double,
    canvasHeight: Double,
    camera: Camera,
    state: GameState,
    rules: GameRules,
    textures: MapTextureCache,
    controlledPlayer: PlayerId,
    visionOpt: Option[VisionGrid],
  ): Unit =
    val map: StaticMap = rules.map
    val cellPx: Double = rect.pxPerTile

    // Outer panel frame
    gc.setFill(PanelBgColor)
    gc.fillRoundRect(rect.panelX, rect.panelY, rect.panelW, rect.panelH, FrameRadius, FrameRadius)
    gc.setStroke(PanelBorderColor)
    gc.setLineWidth(FrameStrokeWidth)
    gc.strokeRoundRect(rect.panelX, rect.panelY, rect.panelW, rect.panelH, FrameRadius, FrameRadius)

    // Baked static terrain + tick-cached Fog of War in 2 single GPU blits
    gc.save()
    gc.setImageSmoothing(false)
    gc.drawImage(textures.minimapTerrainImage, rect.mapX, rect.mapY, rect.mapW, rect.mapH)
    if visionOpt.isDefined then
      gc.drawImage(textures.fogImage, rect.mapX, rect.mapY, rect.mapW, rect.mapH)
    gc.restore()

    // Resource blips
    state.resources.foreach: (rawId, resNode) =>
      state.entities.get(rawId).foreach: base =>
        val (mx, my) = Minimap.worldToMinimap(
          base.transform.position.x.toDouble,
          base.transform.position.y.toDouble,
          rect,
        )
        val color: Color =
          if resNode.kind.tag == ResourceKind.MineralsTag then MineralBlipColor else GasBlipColor
        gc.setFill(color)
        gc.fillRect(mx - ResourceBlipSize * 0.5, my - ResourceBlipSize * 0.5, ResourceBlipSize, ResourceBlipSize)

    // Buildings & visible units
    state.entities.foreach: (rawId, base) =>
      if !state.resources.contains(rawId) then
        val isHostile: Boolean = !base.owner.isNeutral && base.owner != controlledPlayer
        val visible: Boolean =
          !isHostile ||
            visionOpt.forall(_.isVisible(base.transform.position.x.floorInt, base.transform.position.y.floorInt))
        if visible then
          val (mx, my) = Minimap.worldToMinimap(
            base.transform.position.x.toDouble,
            base.transform.position.y.toDouble,
            rect,
          )
          val color: Color = base.owner.value match
            case 1 => Player1Color
            case 2 => Player2Color
            case _ => NeutralColor
          gc.setFill(color)
          if base.spec.isBuilding then
            val side: Double = math.max(MinBuildingBlipPx, base.spec.footprintTiles.toDouble * cellPx)
            gc.fillRect(mx - side * 0.5, my - side * 0.5, side, side)
          else
            gc.fillOval(mx - UnitBlipRadius, my - UnitBlipRadius, UnitBlipRadius * 2.0, UnitBlipRadius * 2.0)

    // White camera viewport rectangle clamped inside the minimap bounds
    val (vw0, vh0) = camera.screenToWorld(0.0, JavaFxClient.HudBarHeight)
    val (vw1, vh1) = camera.screenToWorld(canvasWidth, canvasHeight)
    val clampedX0: Double = Math.clamp(vw0, 0.0, map.width.toDouble)
    val clampedY0: Double = Math.clamp(vh0, 0.0, map.height.toDouble)
    val clampedX1: Double = Math.clamp(vw1, 0.0, map.width.toDouble)
    val clampedY1: Double = Math.clamp(vh1, 0.0, map.height.toDouble)
    val (rx0, ry0) = Minimap.worldToMinimap(clampedX0, clampedY0, rect)
    val (rx1, ry1) = Minimap.worldToMinimap(clampedX1, clampedY1, rect)
    gc.setStroke(ViewportRectColor)
    gc.setLineWidth(ViewportStrokeWidth)
    gc.strokeRect(rx0, ry0, math.max(MinViewportRectPx, rx1 - rx0), math.max(MinViewportRectPx, ry1 - ry0))
  end draw

end FxMinimap
