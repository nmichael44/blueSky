package bluesky.renderer

import bluesky.core.model.{ GameRules, GameState, PlayerId, ResourceKind }
import bluesky.core.world.{ StaticMap, TerrainKind, VisionGrid }
import javafx.scene.canvas.GraphicsContext
import javafx.scene.paint.Color
import scala.annotation.switch

/** Computed screen bounds for the bottom-left interactive minimap panel and its aspect-preserved map area. */
final case class MinimapRect(
  panelX: Double,
  panelY: Double,
  panelW: Double,
  panelH: Double,
  mapX: Double,
  mapY: Double,
  mapW: Double,
  mapH: Double,
  pxPerTile: Double,
):
  def panelRight: Double = panelX + panelW
  def panelBottom: Double = panelY + panelH
end MinimapRect

/** Interactive bottom-left tactical minimap with Fog of War, unit/building blips, viewport frame, and camera jump. */
object Minimap:
  inline val PanelMargin = 12.0
  inline val PanelPadding = 6.0
  inline val MaxInnerWidth = 220.0
  inline val MaxInnerHeight = 160.0
  private inline val Zero = 0.0
  private inline val Half = 0.5
  private inline val One = 1.0
  private inline val Two = 2.0
  private inline val UnitBlipRadius = 2.0
  private inline val ResourceBlipSize = 2.5

  private val PanelBgColor: Color = Color.rgb(10, 14, 20, 0.9)
  private val PanelBorderColor: Color = Color.rgb(72, 92, 120, 0.92)
  private val WalkableColor: Color = Color.rgb(38, 48, 62)
  private val RampColor: Color = Color.rgb(78, 72, 58)
  private val BlockedColor: Color = Color.rgb(18, 22, 30)
  private val ShroudColor: Color = Color.rgb(8, 10, 14, 0.52)
  private val UnexploredColor: Color = Color.rgb(6, 8, 12, 0.94)
  private val MineralBlipColor: Color = Color.rgb(85, 232, 255)
  private val GasBlipColor: Color = Color.rgb(95, 245, 145)
  private val Player1Color: Color = Color.rgb(64, 196, 255)
  private val Player2Color: Color = Color.rgb(255, 92, 92)
  private val NeutralColor: Color = Color.rgb(210, 210, 120)
  private val ViewportRectColor: Color = Color.rgb(245, 250, 255, 0.92)

  /** Computes the bottom-left minimap panel & inner map rectangle preserving the exact aspect ratio of `map`. */
  def layoutFor(canvasWidth: Double, canvasHeight: Double, mapWidth: Int, mapHeight: Int): MinimapRect =
    val safeW: Double = math.max(One, mapWidth.toDouble)
    val safeH: Double = math.max(One, mapHeight.toDouble)
    val scale: Double = math.min(MaxInnerWidth / safeW, MaxInnerHeight / safeH)
    val innerW: Double = safeW * scale
    val innerH: Double = safeH * scale
    val panelW: Double = innerW + PanelPadding * Two
    val panelH: Double = innerH + PanelPadding * Two
    val panelX: Double = PanelMargin
    val panelY: Double = math.max(PanelMargin, canvasHeight - panelH - PanelMargin)
    MinimapRect(
      panelX = panelX,
      panelY = panelY,
      panelW = panelW,
      panelH = panelH,
      mapX = panelX + PanelPadding,
      mapY = panelY + PanelPadding,
      mapW = innerW,
      mapH = innerH,
      pxPerTile = scale,
    )
  end layoutFor

  /** Returns `true` if `(screenX, screenY)` lies inside the minimap panel frame. */
  def containsPoint(screenX: Double, screenY: Double, rect: MinimapRect): Boolean =
    screenX >= rect.panelX && screenX <= rect.panelRight &&
      screenY >= rect.panelY && screenY <= rect.panelBottom
  end containsPoint

  /** Converts a screen point on the minimap to clamped continuous world tile coordinates `(wx, wy)`. */
  def screenToWorld(screenX: Double, screenY: Double, rect: MinimapRect, mapWidth: Int, mapHeight: Int): (Double, Double) =
    val wx: Double = math.max(Zero, math.min(mapWidth.toDouble, (screenX - rect.mapX) / rect.pxPerTile))
    val wy: Double = math.max(Zero, math.min(mapHeight.toDouble, (screenY - rect.mapY) / rect.pxPerTile))
    (wx, wy)
  end screenToWorld

  /** Converts continuous world tile coordinates `(wx, wy)` to screen pixel coordinates inside the minimap. */
  def worldToMinimap(wx: Double, wy: Double, rect: MinimapRect): (Double, Double) =
    (rect.mapX + wx * rect.pxPerTile, rect.mapY + wy * rect.pxPerTile)
  end worldToMinimap

  /** Returns a new `Camera` centered on the world location clicked/dragged at `(screenX, screenY)` on the minimap. */
  def jumpCameraTo(
    screenX: Double,
    screenY: Double,
    rect: MinimapRect,
    mapWidth: Int,
    mapHeight: Int,
    canvasWidth: Double,
    canvasHeight: Double,
    currentCamera: Camera,
    topInsetPx: Double,
  ): Camera =
    val (wx, wy) = screenToWorld(screenX, screenY, rect, mapWidth, mapHeight)
    Camera.centeredOn(
      focusX = wx,
      focusY = wy,
      mapWidth = mapWidth,
      mapHeight = mapHeight,
      viewportWidth = canvasWidth,
      viewportHeight = canvasHeight,
      topInsetPx = topInsetPx,
      pixelsPerTile = currentCamera.pixelsPerTile,
    )
  end jumpCameraTo

  /** Renders the minimap terrain, Fog of War, resources, visible units/buildings, and active camera viewport box. */
  def draw(
    gc: GraphicsContext,
    rect: MinimapRect,
    canvasWidth: Double,
    canvasHeight: Double,
    camera: Camera,
    state: GameState,
    rules: GameRules,
    controlledPlayer: PlayerId,
    visionOpt: Option[VisionGrid],
  ): Unit =
    val map: StaticMap = rules.map
    val cellPx: Double = rect.pxPerTile

    // Outer panel frame
    gc.setFill(PanelBgColor)
    gc.fillRoundRect(rect.panelX, rect.panelY, rect.panelW, rect.panelH, 6.0, 6.0)
    gc.setStroke(PanelBorderColor)
    gc.setLineWidth(1.5)
    gc.strokeRoundRect(rect.panelX, rect.panelY, rect.panelW, rect.panelH, 6.0, 6.0)

    // Terrain + Fog tiles
    var ty: Int = 0
    while ty < map.height do
      var tx: Int = 0
      while tx < map.width do
        val tile = map.tiles(map.indexOf(tx, ty))
        val mx: Double = rect.mapX + tx * cellPx
        val my: Double = rect.mapY + ty * cellPx
        val terrainColor: Color = (tile.terrain.tag: @switch) match
          case TerrainKind.TagWalkable    => WalkableColor
          case TerrainKind.TagUnbuildable => RampColor
          case TerrainKind.TagBlocked     => BlockedColor
          case other                      => throw IllegalStateException(s"Unhandled TerrainKind tag: $other")
        gc.setFill(terrainColor)
        gc.fillRect(mx, my, cellPx + Half, cellPx + Half)

        visionOpt.foreach: vision =>
          val vis: Byte = vision.visibilityAt(tx, ty)
          if vis == VisionGrid.Unexplored then
            gc.setFill(UnexploredColor)
            gc.fillRect(mx, my, cellPx + Half, cellPx + Half)
          else if vis == VisionGrid.Shroud then
            gc.setFill(ShroudColor)
            gc.fillRect(mx, my, cellPx + Half, cellPx + Half)
        tx += 1
      ty += 1

    // Resource blips
    state.resources.foreach: (rawId, resNode) =>
      state.entities.get(rawId).foreach: base =>
        val (mx, my) = worldToMinimap(base.transform.position.x.toDouble, base.transform.position.y.toDouble, rect)
        val color: Color =
          if resNode.kind.tag == ResourceKind.TagMinerals then MineralBlipColor else GasBlipColor
        gc.setFill(color)
        gc.fillRect(mx - ResourceBlipSize * Half, my - ResourceBlipSize * Half, ResourceBlipSize, ResourceBlipSize)

    // Buildings & visible units
    state.entities.foreach: (rawId, base) =>
      if !state.resources.contains(rawId) then
        val isHostile: Boolean = !base.owner.isNeutral && base.owner != controlledPlayer
        val visible: Boolean =
          !isHostile || visionOpt.forall(_.isVisible(base.transform.position.x.floorInt, base.transform.position.y.floorInt))
        if visible then
          val (mx, my) = worldToMinimap(base.transform.position.x.toDouble, base.transform.position.y.toDouble, rect)
          val color: Color = base.owner.value match
            case 1 => Player1Color
            case 2 => Player2Color
            case _ => NeutralColor
          gc.setFill(color)
          rules.specOf(base.kind) match
            case Some(spec) if spec.isBuilding =>
              val side: Double = math.max(3.5, spec.footprintTiles.toDouble * cellPx)
              gc.fillRect(mx - side * Half, my - side * Half, side, side)
            case _ =>
              gc.fillOval(mx - UnitBlipRadius, my - UnitBlipRadius, UnitBlipRadius * Two, UnitBlipRadius * Two)

    // White camera viewport rectangle clamped inside the minimap bounds
    val (vw0, vh0) = camera.screenToWorld(Zero, JavaFxClient.HudBarHeight)
    val (vw1, vh1) = camera.screenToWorld(canvasWidth, canvasHeight)
    val clampedX0: Double = math.max(Zero, math.min(map.width.toDouble, vw0))
    val clampedY0: Double = math.max(Zero, math.min(map.height.toDouble, vh0))
    val clampedX1: Double = math.max(Zero, math.min(map.width.toDouble, vw1))
    val clampedY1: Double = math.max(Zero, math.min(map.height.toDouble, vh1))
    val (rx0, ry0) = worldToMinimap(clampedX0, clampedY0, rect)
    val (rx1, ry1) = worldToMinimap(clampedX1, clampedY1, rect)
    gc.setStroke(ViewportRectColor)
    gc.setLineWidth(1.4)
    gc.strokeRect(rx0, ry0, math.max(Two, rx1 - rx0), math.max(Two, ry1 - ry0))
  end draw

end Minimap
