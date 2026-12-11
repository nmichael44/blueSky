package bluesky.core.world

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.TileCoord
import munit.FunSuite

final class StaticMapSuite extends FunSuite:

  private inline val MapWidth = 16
  private inline val MapHeight = 12
  private inline val WallX = 5
  private inline val RampY = 6
  private inline val WallSampleY = 3
  private inline val OriginCoord = 0
  private inline val NegativeCoord = -1
  private inline val SampleTileX = 3
  private inline val SampleTileY = 4
  private inline val OutOfBoundsLow = -5
  private inline val OutOfBoundsHigh = 999
  private inline val ClampProbeLowX = -2
  private inline val ClampProbeLowY = -3
  private inline val ClampProbeHigh = 100

  private def buildWalledMap: StaticMap =
    StaticMap.fromBuilder(MapWidth, MapHeight): (x, y) =>
      if x == WallX && y < RampY then Tile.Wall
      else if x == WallX && y == RampY then Tile.Ramp
      else Tile.Open
  end buildWalledMap

  private val walledMap: StaticMap = buildWalledMap

  test("bounds, walkability, and buildability respect tile terrain"):
    assert(walledMap.inBounds(OriginCoord, OriginCoord))
    assert(!walledMap.inBounds(NegativeCoord, OriginCoord))
    assert(!walledMap.inBounds(MapWidth, OriginCoord))
    assert(!walledMap.isWalkable(WallX, WallSampleY))
    assert(!walledMap.isBuildable(WallX, WallSampleY))
    assert(walledMap.isWalkable(WallX, RampY))
    assert(!walledMap.isBuildable(WallX, RampY))
    assert(walledMap.isWalkable(OriginCoord, OriginCoord))
    assert(walledMap.isBuildable(OriginCoord, OriginCoord))

  test("worldToTile and tileCenter round-trip and clamp out-of-bounds coordinates"):
    val coord: TileCoord = TileCoord(SampleTileX, SampleTileY)
    val center: Vec2 = walledMap.tileCenter(coord)
    val expectedCenter: Vec2 = Vec2(Fixed.fromInt(SampleTileX) + Fixed.Half, Fixed.fromInt(SampleTileY) + Fixed.Half)
    assertEquals(center, expectedCenter)
    assertEquals(walledMap.worldToTile(center), coord)
    assertEquals(
      walledMap.worldToTile(Vec2.fromInts(OutOfBoundsLow, OutOfBoundsHigh)),
      TileCoord(OriginCoord, MapHeight - 1),
    )

  test("clampToBounds keeps entity circle inside map borders"):
    val radius: Fixed = Fixed.Half
    val clampedLow: Vec2 = walledMap.clampToBounds(Vec2.fromInts(ClampProbeLowX, ClampProbeLowY), radius)
    val clampedHigh: Vec2 = walledMap.clampToBounds(Vec2.fromInts(ClampProbeHigh, ClampProbeHigh), radius)
    assertEquals(clampedLow, Vec2(radius, radius))
    assertEquals(clampedHigh, Vec2(Fixed.fromInt(MapWidth) - radius, Fixed.fromInt(MapHeight) - radius))

  test("value-based equality matches identical maps"):
    val copyMap: StaticMap = buildWalledMap
    assertEquals(walledMap, copyMap)
    assertEquals(walledMap.hashCode(), copyMap.hashCode())

end StaticMapSuite
