package bluesky.core.world

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.TileCoord

enum TerrainKind(val tag: Int) derives CanEqual:
  case Walkable extends TerrainKind(TerrainKind.TagWalkable)
  case Unbuildable extends TerrainKind(TerrainKind.TagUnbuildable)
  case Blocked extends TerrainKind(TerrainKind.TagBlocked)
end TerrainKind

object TerrainKind:
  inline val TagWalkable = 1
  inline val TagUnbuildable = 2
  inline val TagBlocked = 3
end TerrainKind

final case class Tile(
  terrain: TerrainKind,
  elevation: Int,
) derives CanEqual:
  def isWalkable: Boolean = terrain != TerrainKind.Blocked
  def isBuildable: Boolean = terrain == TerrainKind.Walkable
end Tile

object Tile:
  private inline val DefaultElevation = 0

  val Open: Tile = Tile(TerrainKind.Walkable, DefaultElevation)
  val Wall: Tile = Tile(TerrainKind.Blocked, DefaultElevation)
  val Ramp: Tile = Tile(TerrainKind.Unbuildable, DefaultElevation)
end Tile

final class StaticMap private (
  val width: Int,
  val height: Int,
  val tiles: IArray[Tile],
):
  import StaticMap.*

  val widthFixed: Fixed = Fixed.fromInt(width)
  val heightFixed: Fixed = Fixed.fromInt(height)

  def inBounds(x: Int, y: Int): Boolean =
    x >= MinCoord && x < width && y >= MinCoord && y < height
  end inBounds

  def inBounds(coord: TileCoord): Boolean = inBounds(coord.x, coord.y)

  def indexOf(x: Int, y: Int): Int = y * width + x

  def tileAt(x: Int, y: Int): Option[Tile] =
    if inBounds(x, y) then Some(tiles(indexOf(x, y))) else None
  end tileAt

  def tileAt(coord: TileCoord): Option[Tile] = tileAt(coord.x, coord.y)

  def isWalkable(x: Int, y: Int): Boolean =
    inBounds(x, y) && tiles(indexOf(x, y)).isWalkable
  end isWalkable

  def isWalkable(coord: TileCoord): Boolean = isWalkable(coord.x, coord.y)

  def isBuildable(x: Int, y: Int): Boolean =
    inBounds(x, y) && tiles(indexOf(x, y)).isBuildable
  end isBuildable

  def worldToTile(pos: Vec2): TileCoord =
    val tx: Int = math.max(MinCoord, math.min(width - CoordStep, pos.x.floorInt))
    val ty: Int = math.max(MinCoord, math.min(height - CoordStep, pos.y.floorInt))
    TileCoord(tx, ty)
  end worldToTile

  def tileCenter(coord: TileCoord): Vec2 =
    Vec2(Fixed.fromInt(coord.x) + Fixed.Half, Fixed.fromInt(coord.y) + Fixed.Half)
  end tileCenter

  def clampToBounds(pos: Vec2, radius: Fixed): Vec2 =
    val minX: Fixed = Fixed.min(radius, widthFixed)
    val maxX: Fixed = Fixed.max(minX, widthFixed - radius)
    val minY: Fixed = Fixed.min(radius, heightFixed)
    val maxY: Fixed = Fixed.max(minY, heightFixed - radius)
    Vec2(pos.x.clamp(minX, maxX), pos.y.clamp(minY, maxY))
  end clampToBounds

  override def equals(other: Any): Boolean =
    other match
      case that: StaticMap =>
        width == that.width && height == that.height && tiles.sameElements(that.tiles)
      case _ =>
        false
  end equals

  override def hashCode(): Int =
    var h: Int = width * HashPrime + height
    var i: Int = MinCoord
    while i < tiles.length do
      h = h * HashPrime + tiles(i).hashCode()
      i += CoordStep
    h
  end hashCode

end StaticMap

object StaticMap:
  private inline val MinCoord = 0
  private inline val CoordStep = 1
  private inline val HashPrime = 31
  inline val DefaultArenaSize = 64

  given CanEqual[StaticMap, StaticMap] = CanEqual.derived

  def fromBuilder(width: Int, height: Int)(buildTile: (Int, Int) => Tile): StaticMap =
    require(width > MinCoord && height > MinCoord, s"Map dimensions must be positive: ${width}x$height")
    val buffer: Array[Tile] = new Array[Tile](width * height)
    var y: Int = MinCoord
    while y < height do
      val rowOffset: Int = y * width
      var x: Int = MinCoord
      while x < width do
        buffer(rowOffset + x) = buildTile(x, y)
        x += CoordStep
      y += CoordStep
    StaticMap(width, height, IArray.unsafeFromArray(buffer))
  end fromBuilder

  def open(width: Int, height: Int): StaticMap =
    fromBuilder(width, height)((_, _) => Tile.Open)
  end open

  val DefaultArena: StaticMap = open(DefaultArenaSize, DefaultArenaSize)

end StaticMap
