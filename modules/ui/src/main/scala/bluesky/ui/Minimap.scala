package bluesky.ui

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

/** Pure bottom-left tactical minimap layout, coordinate mapping, and camera jump helpers. */
object Minimap:
  inline val PanelMargin = 12.0
  inline val PanelPadding = 6.0
  inline val MaxInnerWidth = 220.0
  inline val MaxInnerHeight = 160.0

  /** Computes the bottom-left minimap panel & inner map rectangle preserving the exact aspect ratio of `map`. */
  def layoutFor(canvasWidth: Double, canvasHeight: Double, mapWidth: Int, mapHeight: Int): MinimapRect =
    val safeW: Double = math.max(1.0, mapWidth.toDouble)
    val safeH: Double = math.max(1.0, mapHeight.toDouble)
    val scale: Double = math.min(MaxInnerWidth / safeW, MaxInnerHeight / safeH)
    val innerW: Double = safeW * scale
    val innerH: Double = safeH * scale
    val panelW: Double = innerW + PanelPadding * 2.0
    val panelH: Double = innerH + PanelPadding * 2.0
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
  def screenToWorld(
    screenX: Double,
    screenY: Double,
    rect: MinimapRect,
    mapWidth: Int,
    mapHeight: Int,
  ): (Double, Double) =
    val wx: Double = Math.clamp((screenX - rect.mapX) / rect.pxPerTile, 0.0, mapWidth.toDouble)
    val wy: Double = Math.clamp((screenY - rect.mapY) / rect.pxPerTile, 0.0, mapHeight.toDouble)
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

end Minimap
