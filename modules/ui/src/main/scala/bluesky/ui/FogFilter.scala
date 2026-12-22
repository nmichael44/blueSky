package bluesky.ui

import bluesky.core.world.VisionGrid

/** Fog-of-War visibility checks for transient world-space effects (tracers, projectiles, splashes, order lines).
  *
  * Entities are already filtered by the renderers; these helpers keep combat effects and order-line endpoints from
  * leaking enemy activity through shroud or unexplored tiles. `visionOpt = None` means fog is disabled.
  */
object FogFilter:

  /** True when fog is disabled or the tile containing world point `(wx, wy)` is currently `Visible`. */
  def isPointVisible(visionOpt: Option[VisionGrid], wx: Double, wy: Double): Boolean =
    visionOpt.forall(_.isVisible(math.floor(wx).toInt, math.floor(wy).toInt))
  end isPointVisible

  /** True when either endpoint of a segment is visible, so shots fired into or out of view still show. */
  def isSegmentVisible(visionOpt: Option[VisionGrid], x0: Double, y0: Double, x1: Double, y1: Double): Boolean =
    isPointVisible(visionOpt, x0, y0) || isPointVisible(visionOpt, x1, y1)
  end isSegmentVisible

end FogFilter
