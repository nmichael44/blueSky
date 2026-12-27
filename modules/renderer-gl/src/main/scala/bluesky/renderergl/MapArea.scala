package bluesky.renderergl

import bluesky.ui.Camera

/** Axis-aligned rectangle on the map, in tiles. */
final case class MapArea(minX: Double, minY: Double, maxX: Double, maxY: Double):
  def overlaps(other: MapArea): Boolean =
    minX <= other.maxX && maxX >= other.minX && minY <= other.maxY && maxY >= other.minY
  end overlaps
end MapArea

object MapArea:
  /** Room for tall objects outside the visible ground that still reach, or cast shadows, into the picture. */
  private inline val MarginTiles = 5.0

  /** Everything that can influence what `camera` shows. */
  def around(camera: Camera): MapArea =
    val corners: Vector[(Double, Double)] = camera.groundFootprint
    val xs: Vector[Double] = corners.map(_(0))
    val ys: Vector[Double] = corners.map(_(1))
    MapArea(xs.min - MarginTiles, ys.min - MarginTiles, xs.max + MarginTiles, ys.max + MarginTiles)
  end around
end MapArea
