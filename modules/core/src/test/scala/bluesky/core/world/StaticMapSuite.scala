package bluesky.core.world

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.TileCoord
import munit.FunSuite

final class StaticMapSuite extends FunSuite:

  private inline val MapWidth = 16
  private inline val MapHeight = 12
  private inline val WallX = 5

  private val walledMap: StaticMap =
    StaticMap.fromBuilder(MapWidth, MapHeight): (x, y) =>
      if x == WallX && y < 6 then Tile.Wall
      else if x == WallX && y == 6 then Tile.Ramp
      else Tile.Open

  test("bounds, walkability, and buildability respect tile terrain"):
    assert(walledMap.inBounds(0, 0))
    assert(!walledMap.inBounds(-1, 0))
    assert(!walledMap.inBounds(MapWidth, 0))
    assert(!walledMap.isWalkable(WallX, 3))
    assert(!walledMap.isBuildable(WallX, 3))
    assert(walledMap.isWalkable(WallX, 6))
    assert(!walledMap.isBuildable(WallX, 6))
    assert(walledMap.isWalkable(0, 0))
    assert(walledMap.isBuildable(0, 0))

  test("worldToTile and tileCenter round-trip and clamp out-of-bounds coordinates"):
    val coord: TileCoord = TileCoord(3, 4)
    val center: Vec2 = walledMap.tileCenter(coord)
    assertEquals(center, Vec2(Fixed.fromRatio(7L, 2L), Fixed.fromRatio(9L, 2L)))
    assertEquals(walledMap.worldToTile(center), coord)
    assertEquals(walledMap.worldToTile(Vec2.fromInts(-5, 999)), TileCoord(0, MapHeight - 1))

  test("clampToBounds keeps entity circle inside map borders"):
    val radius: Fixed = Fixed.Half
    val clampedLow: Vec2 = walledMap.clampToBounds(Vec2.fromInts(-2, -3), radius)
    val clampedHigh: Vec2 = walledMap.clampToBounds(Vec2.fromInts(100, 100), radius)
    assertEquals(clampedLow, Vec2(radius, radius))
    assertEquals(clampedHigh, Vec2(Fixed.fromInt(MapWidth) - radius, Fixed.fromInt(MapHeight) - radius))

  test("value-based equality matches identical maps"):
    val copyMap: StaticMap =
      StaticMap.fromBuilder(MapWidth, MapHeight): (x, y) =>
        if x == WallX && y < 6 then Tile.Wall
        else if x == WallX && y == 6 then Tile.Ramp
        else Tile.Open
    assertEquals(walledMap, copyMap)
    assertEquals(walledMap.hashCode(), copyMap.hashCode())

end StaticMapSuite
