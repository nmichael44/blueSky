package bluesky.renderer

/** Immutable 2D orthographic camera mapping continuous world tile coordinates to screen pixels. */
final case class Camera(
  originX: Double,
  originY: Double,
  pixelsPerTile: Double,
) derives CanEqual:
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
    val clampedScale: Double = math.max(MinPixelsPerTile, math.min(MaxPixelsPerTile, pixelsPerTile * factor))
    val newOriginX: Double = anchorWx - (screenX / clampedScale)
    val newOriginY: Double = anchorWy - (screenY / clampedScale)
    Camera(newOriginX, newOriginY, clampedScale)
  end zoomAt

end Camera

object Camera:
  inline val DefaultPixelsPerTile = 28.0
  inline val MinPixelsPerTile = 10.0
  inline val MaxPixelsPerTile = 96.0
  private inline val ZeroOrigin = 0.0

  val Initial: Camera = Camera(ZeroOrigin, ZeroOrigin, DefaultPixelsPerTile)
end Camera
