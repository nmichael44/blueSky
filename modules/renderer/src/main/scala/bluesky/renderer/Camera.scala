package bluesky.renderer

/** Immutable 2D orthographic camera mapping continuous world tile coordinates to screen pixels. */
final case class Camera(
  originX: Double,
  originY: Double,
  pixelsPerTile: Double,
):
  import Camera.*

  def worldToScreen(wx: Double, wy: Double): (Double, Double) =
    ((wx - originX) * pixelsPerTile, (wy - originY) * pixelsPerTile)
  end worldToScreen

  def screenToWorld(sx: Double, sy: Double): (Double, Double) =
    (originX + (sx / pixelsPerTile), originY + (sy / pixelsPerTile))
  end screenToWorld

  def panByPixels(dxPixels: Double, dyPixels: Double): Camera =
    copy(
      originX = originX - (dxPixels / pixelsPerTile),
      originY = originY - (dyPixels / pixelsPerTile),
    )
  end panByPixels

  def panByTiles(dxTiles: Double, dyTiles: Double): Camera =
    copy(originX = originX + dxTiles, originY = originY + dyTiles)
  end panByTiles

  /** Zooms smoothly while keeping the world point under `(screenX, screenY)` anchored. */
  def zoomAt(factor: Double, screenX: Double, screenY: Double): Camera =
    val (anchorWx, anchorWy) = screenToWorld(screenX, screenY)
    val clampedScale: Double = Math.clamp(pixelsPerTile * factor, MinPixelsPerTile, MaxPixelsPerTile)
    val newOriginX: Double = anchorWx - (screenX / clampedScale)
    val newOriginY: Double = anchorWy - (screenY / clampedScale)
    Camera(newOriginX, newOriginY, clampedScale)
  end zoomAt

  /** Clamps zoom and origin so the map always fills the viewport with zero empty edge void. */
  def clampedToMap(
    mapWidth: Int,
    mapHeight: Int,
    viewportWidth: Double,
    viewportHeight: Double,
    topInsetPx: Double = Camera.ZeroOrigin,
  ): Camera =
    val usableHeightPx: Double = math.max(Camera.One, viewportHeight - topInsetPx)
    val safeViewportW: Double = math.max(Camera.One, viewportWidth)
    val minFillScale: Double = math.max(safeViewportW / mapWidth.toDouble, usableHeightPx / mapHeight.toDouble)
    val effectiveScale: Double = Math.clamp(math.max(pixelsPerTile, minFillScale), Camera.MinPixelsPerTile, Camera.MaxPixelsPerTile)

    val viewTilesW: Double = safeViewportW / effectiveScale
    val viewTilesH: Double = usableHeightPx / effectiveScale
    val topInsetTiles: Double = topInsetPx / effectiveScale

    val clampedX: Double =
      if mapWidth.toDouble <= viewTilesW then (mapWidth.toDouble - viewTilesW) / Camera.Half
      else Math.clamp(originX, Camera.ZeroOrigin, mapWidth.toDouble - viewTilesW)

    val rawY: Double = originY + (topInsetPx / pixelsPerTile)
    val clampedRawY: Double =
      if mapHeight.toDouble <= viewTilesH then (mapHeight.toDouble - viewTilesH) / Camera.Half
      else Math.clamp(rawY, Camera.ZeroOrigin, mapHeight.toDouble - viewTilesH)

    Camera(originX = clampedX, originY = clampedRawY - topInsetTiles, pixelsPerTile = effectiveScale)
  end clampedToMap

end Camera

object Camera:
  inline val DefaultPixelsPerTile = 28.0
  inline val MinPixelsPerTile = 10.0
  inline val MaxPixelsPerTile = 96.0
  private inline val ZeroOrigin = 0.0
  private inline val One = 1.0
  private inline val Half = 2.0

  val Initial: Camera = Camera(ZeroOrigin, ZeroOrigin, DefaultPixelsPerTile)

  /** Centers the camera on `(focusX, focusY)` clamped within map bounds, or centers the whole map when it fits the viewport. */
  def centeredOn(
    focusX: Double,
    focusY: Double,
    mapWidth: Int,
    mapHeight: Int,
    viewportWidth: Double,
    viewportHeight: Double,
    topInsetPx: Double = ZeroOrigin,
    pixelsPerTile: Double = DefaultPixelsPerTile,
  ): Camera =
    val viewTilesW: Double = viewportWidth / pixelsPerTile
    val usableHeightPx: Double = math.max(ZeroOrigin, viewportHeight - topInsetPx)
    val viewTilesH: Double = usableHeightPx / pixelsPerTile
    val topInsetTiles: Double = topInsetPx / pixelsPerTile

    val originX: Double =
      if mapWidth.toDouble <= viewTilesW then (mapWidth.toDouble - viewTilesW) / Half
      else Math.clamp(focusX - viewTilesW / Half, ZeroOrigin, mapWidth.toDouble - viewTilesW)

    val rawOriginY: Double =
      if mapHeight.toDouble <= viewTilesH then (mapHeight.toDouble - viewTilesH) / Half
      else Math.clamp(focusY - viewTilesH / Half, ZeroOrigin, mapHeight.toDouble - viewTilesH)

    Camera(originX = originX, originY = rawOriginY - topInsetTiles, pixelsPerTile = pixelsPerTile)
  end centeredOn
end Camera
