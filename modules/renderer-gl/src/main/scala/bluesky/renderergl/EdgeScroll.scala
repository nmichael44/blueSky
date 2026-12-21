package bluesky.renderergl

/** Pure RTS camera edge-scrolling velocity computation from cursor position and viewport size. */
object EdgeScroll:
  inline val DefaultMarginPx = 18.0
  inline val DefaultPanTilesPerSec = 30.0

  /** Returns normalized pan direction `(dirX, dirY)` in `[-1, 1]^2` when cursor rests near viewport edges. */
  def direction(
    cursorX: Double,
    cursorY: Double,
    viewportWidth: Double,
    viewportHeight: Double,
    cursorInsideWindow: Boolean,
    marginPx: Double = DefaultMarginPx,
  ): (Double, Double) =
    if !cursorInsideWindow || viewportWidth <= marginPx * 2.0 || viewportHeight <= marginPx * 2.0 then
      (0.0, 0.0)
    else
      val dx: Double =
        if cursorX <= marginPx then -1.0
        else if cursorX >= viewportWidth - marginPx then 1.0
        else 0.0
      val dy: Double =
        if cursorY <= marginPx then -1.0
        else if cursorY >= viewportHeight - marginPx then 1.0
        else 0.0
      if dx != 0.0 && dy != 0.0 then
        val invSqrt2: Double = 1.0 / math.sqrt(2.0)
        (dx * invSqrt2, dy * invSqrt2)
      else (dx, dy)
  end direction

  /** Computes tile displacement `(dxTiles, dyTiles)` for the current frame delta `dtSec`. */
  def deltaTiles(
    cursorX: Double,
    cursorY: Double,
    viewportWidth: Double,
    viewportHeight: Double,
    cursorInsideWindow: Boolean,
    dtSec: Double,
    panTilesPerSec: Double = DefaultPanTilesPerSec,
    marginPx: Double = DefaultMarginPx,
  ): (Double, Double) =
    val (dx, dy) = direction(cursorX, cursorY, viewportWidth, viewportHeight, cursorInsideWindow, marginPx)
    val step: Double = panTilesPerSec * dtSec
    (dx * step, dy * step)
  end deltaTiles

end EdgeScroll
