package bluesky.renderer

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.*
import bluesky.core.world.{ StaticMap, Tile, VisionGrid }
import munit.FunSuite
import scala.collection.immutable.IntMap

final class MapTextureCacheSuite extends FunSuite:

  test("encodeMinimapTerrainPixels maps Walkable, Ramp, and Wall tiles to exact ARGB pixels"):
    val map: StaticMap = StaticMap.fromBuilder(3, 1): (x, _) =>
      if x == 0 then Tile.Open
      else if x == 1 then Tile.Ramp
      else Tile.Wall

    val pixels: Array[Int] = MapTextureCache.encodeMinimapTerrainPixels(map)
    assertEquals(pixels.length, 3)
    assertEquals(pixels(0), MapTextureCache.ArgbWalkable)
    assertEquals(pixels(1), MapTextureCache.ArgbRamp)
    assertEquals(pixels(2), MapTextureCache.ArgbBlocked)

    val img = MapTextureCache.buildMinimapTerrainImage(map)
    val reader = img.getPixelReader.nn
    assertEquals(reader.getArgb(0, 0), MapTextureCache.ArgbWalkable)
    assertEquals(reader.getArgb(1, 0), MapTextureCache.ArgbRamp)
    assertEquals(reader.getArgb(2, 0), MapTextureCache.ArgbBlocked)

  test("encodeFogPixels encodes Visible, Shroud, and Unexplored states cleanly"):
    val player1: PlayerId = PlayerId(1)
    val marineKind: UnitKindId = UnitKindId(1)
    val rules: GameRules = GameRules.fromSpecs(
      Seq(
        UnitSpec(
          marineKind,
          "Marine",
          Fixed.fromInt(45),
          Fixed.fromInt(4),
          Fixed.Half,
          1,
          MovementLayer.Ground,
          sightRange = Fixed.fromInt(2),
        ),
      ),
      StaticMap.open(10, 10),
    )
    val entities: IntMap[EntityBase] = IntMap(
      1 -> EntityBase(marineKind, player1, Transform(Vec2.fromInts(1, 1), Fixed.Zero, Fixed.Half)),
    )
    val vision1: VisionGrid = VisionGrid.update(None, 10, 10, player1, entities, rules)
    // Move unit away so (1,1) transitions Visible -> Shroud while (9,9) stays Unexplored
    val movedEntities: IntMap[EntityBase] = IntMap(
      1 -> EntityBase(marineKind, player1, Transform(Vec2.fromInts(5, 5), Fixed.Zero, Fixed.Half)),
    )
    val vision2: VisionGrid = VisionGrid.update(Some(vision1), 10, 10, player1, movedEntities, rules)

    val buf: Array[Int] = new Array[Int](100)
    MapTextureCache.encodeFogPixels(vision2, buf)
    assertEquals(buf(5 * 10 + 5), MapTextureCache.ArgbVisibleFog)
    assertEquals(buf(1 * 10 + 1), MapTextureCache.ArgbShroudFog)
    assertEquals(buf(9 * 10 + 9), MapTextureCache.ArgbUnexploredFog)

end MapTextureCacheSuite
