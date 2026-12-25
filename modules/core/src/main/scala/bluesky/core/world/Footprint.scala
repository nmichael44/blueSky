package bluesky.core.world

import bluesky.core.model.TileCoord

/** The `size` x `size` tiles that a building stands on. `anchor` is the one with the lowest `x` and `y`. */
final case class Footprint(anchor: TileCoord, size: Int) derives CanEqual:

  def contains(tile: TileCoord): Boolean =
    tile.x >= anchor.x && tile.x < anchor.x + size && tile.y >= anchor.y && tile.y < anchor.y + size
  end contains

end Footprint
