package bluesky.core.world

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.math.HashCodes.HashPrime
import bluesky.core.model.TileCoord

enum TerrainKind(val tag: Int) derives CanEqual:
  case Walkable extends TerrainKind(TerrainKind.WalkableTag)
  case Unbuildable extends TerrainKind(TerrainKind.UnbuildableTag)
  case Blocked extends TerrainKind(TerrainKind.BlockedTag)
end TerrainKind

object TerrainKind:
  inline val WalkableTag = 0
  inline val UnbuildableTag = 1
  inline val BlockedTag = 2
end TerrainKind

final case class Tile(
  terrain: TerrainKind,
  elevation: Int,
):
  def isWalkable: Boolean = terrain != TerrainKind.Blocked
  def isBuildable: Boolean = terrain == TerrainKind.Walkable
  def isWater: Boolean = terrain.tag == TerrainKind.BlockedTag && elevation < 0
end Tile

object Tile:
  private inline val DefaultElevation = 0
  private inline val WaterElevation = -1

  val Open: Tile = Tile(TerrainKind.Walkable, DefaultElevation)
  val Wall: Tile = Tile(TerrainKind.Blocked, DefaultElevation)
  val Water: Tile = Tile(TerrainKind.Blocked, WaterElevation)
  val Ramp: Tile = Tile(TerrainKind.Unbuildable, DefaultElevation)

  def openAt(elevation: Int): Tile = Tile(TerrainKind.Walkable, elevation)
  def wallAt(elevation: Int): Tile = Tile(TerrainKind.Blocked, elevation)
  def rampAt(elevation: Int): Tile = Tile(TerrainKind.Unbuildable, elevation)
end Tile

final class StaticMap private (
  val width: Int,
  val height: Int,
  val tiles: IArray[Tile],
):
  import StaticMap.*

  val widthFixed: Fixed = Fixed.fromInt(width)
  val heightFixed: Fixed = Fixed.fromInt(height)

  val elevations: IArray[Int] =
    val buf: Array[Int] = new Array[Int](tiles.length)
    var i: Int = 0
    while i < tiles.length do
      buf(i) = tiles(i).elevation
      i += 1
    IArray.unsafeFromArray(buf)

  val walkable: IArray[Boolean] = tiles.map(_.isWalkable)

  val hasWater: Boolean =
    var found: Boolean = false
    var i: Int = 0
    while i < tiles.length && !found do
      if tiles(i).isWater then found = true
      i += 1
    found

  val maxElevation: Int =
    var highest: Int = Int.MinValue
    var i: Int = 0
    while i < elevations.length do
      if elevations(i) > highest then highest = elevations(i)
      i += 1
    highest

  val hasElevation: Boolean =
    if elevations.isEmpty then false
    else
      val first: Int = elevations(0)
      var varies: Boolean = false
      var i: Int = 1
      while i < elevations.length && !varies do
        if elevations(i) != first then varies = true
        i += 1
      varies

  def elevationAt(x: Int, y: Int): Int =
    if inBounds(x, y) then elevations(indexOf(x, y))
    else 0
  end elevationAt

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
    val tx: Int = Math.clamp(pos.x.floorInt, MinCoord, width - CoordStep)
    val ty: Int = Math.clamp(pos.y.floorInt, MinCoord, height - CoordStep)
    TileCoord(tx, ty)
  end worldToTile

  def tileCenter(coord: TileCoord): Vec2 =
    Vec2(Fixed.fromInt(coord.x) + Fixed.Half, Fixed.fromInt(coord.y) + Fixed.Half)
  end tileCenter

  /** Returns the Euclidean-nearest statically walkable tile to `goal` (deterministic tie-break by `(distSq, y, x)`). */
  def nearestWalkableTile(goal: TileCoord): Option[TileCoord] =
    val gx: Int = Math.clamp(goal.x, MinCoord, width - CoordStep)
    val gy: Int = Math.clamp(goal.y, MinCoord, height - CoordStep)
    if isWalkable(gx, gy) then Some(TileCoord(gx, gy))
    else
      val maxRing: Int = math.max(math.max(gx, width - CoordStep - gx), math.max(gy, height - CoordStep - gy))
      var bestDistSq: Int = Int.MaxValue
      var bestX: Int = -1
      var bestY: Int = -1
      var ring: Int = 1
      while ring <= maxRing && (bestDistSq == Int.MaxValue || ring * ring <= bestDistSq) do
        val dyMin: Int = math.max(-ring, -gy)
        val dyMax: Int = math.min(ring, height - CoordStep - gy)
        val dxMin: Int = math.max(-ring, -gx)
        val dxMax: Int = math.min(ring, width - CoordStep - gx)
        var dy: Int = dyMin
        while dy <= dyMax do
          val y: Int = gy + dy
          val isEdgeRow: Boolean = math.abs(dy) == ring
          var dx: Int = dxMin
          while dx <= dxMax do
            if isEdgeRow || math.abs(dx) == ring then
              val x: Int = gx + dx
              if walkable(indexOf(x, y)) then
                val d2: Int = dx * dx + dy * dy
                if d2 < bestDistSq || (d2 == bestDistSq && (y < bestY || (y == bestY && x < bestX))) then
                  bestDistSq = d2
                  bestX = x
                  bestY = y
            dx += 1
          dy += 1
        ring += 1
      if bestX >= 0 then Some(TileCoord(bestX, bestY)) else None
  end nearestWalkableTile

  /** Returns `pos` unchanged if its tile is walkable, otherwise the center of the nearest statically walkable tile. */
  def snapToWalkable(pos: Vec2): Vec2 =
    val tile: TileCoord = worldToTile(pos)
    if isWalkable(tile) then pos
    else nearestWalkableTile(tile).fold(pos)(tileCenter)
  end snapToWalkable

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
  inline val DefaultArenaSize = 64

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
