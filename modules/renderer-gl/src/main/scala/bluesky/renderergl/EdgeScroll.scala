package bluesky.renderergl

/** Pure RTS camera edge-scrolling velocity computation from cursor position and viewport size. */
object EdgeScroll:
  inline val DefaultMarginPx = 18.0
  inline val DefaultPanTilesPerSec = 30.0

  private val InvSqrt2: Double = 1.0 / math.sqrt(2.0)
  val Zero: (Double, Double) = (0.0, 0.0)

  // Pre-allocated 3x3 direction table indexed by `(dy + 1) * 3 + (dx + 1)` for `dx, dy in {-1, 0, 1}`.
  private val Directions: IArray[(Double, Double)] = IArray(
    (-InvSqrt2, -InvSqrt2),
    (0.0, -1.0),
    (InvSqrt2, -InvSqrt2),
    (-1.0, 0.0),
    Zero,
    (1.0, 0.0),
    (-InvSqrt2, InvSqrt2),
    (0.0, 1.0),
    (InvSqrt2, InvSqrt2),
  )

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
      Zero
    else
      val ix: Int =
        if cursorX <= marginPx then 0
        else if cursorX >= viewportWidth - marginPx then 2
        else 1
      val rowOffset: Int =
        if cursorY <= marginPx then 0
        else if cursorY >= viewportHeight - marginPx then 6
        else 3
      Directions(rowOffset + ix)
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
    val dir: (Double, Double) = direction(cursorX, cursorY, viewportWidth, viewportHeight, cursorInsideWindow, marginPx)
    if dir eq Zero then Zero
    else
      val step: Double = panTilesPerSec * dtSec
      (dir._1 * step, dir._2 * step)
  end deltaTiles

end EdgeScroll
