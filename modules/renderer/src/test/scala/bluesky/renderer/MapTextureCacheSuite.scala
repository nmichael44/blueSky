package bluesky.renderer

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.*
import bluesky.core.world.{ StaticMap, Tile, VisionGrid }
import munit.FunSuite
import scala.annotation.switch
import scala.collection.immutable.IntMap

final class MapTextureCacheSuite extends FunSuite:

  test("encodeMinimapTerrainPixels maps Walkable, HighGround, Ramp, and Wall tiles to exact ARGB pixels"):
    val map: StaticMap = StaticMap.fromBuilder(4, 1): (x, _) =>
      (x: @switch) match
        case 0 => Tile.Open
        case 1 => Tile.openAt(1)
        case 2 => Tile.Ramp
        case _ => Tile.Wall

    val pixels: Array[Int] = MapTextureCache.encodeMinimapTerrainPixels(map)
    assertEquals(pixels.length, 4)
    assertEquals(pixels(0), MapTextureCache.ArgbWalkable)
    assertEquals(pixels(1), MapTextureCache.ArgbHighGround)
    assertEquals(pixels(2), MapTextureCache.ArgbRamp)
    assertEquals(pixels(3), MapTextureCache.ArgbBlocked)

    val img = MapTextureCache.buildMinimapTerrainImage(map)
    val reader = img.getPixelReader.nn
    assertEquals(reader.getArgb(0, 0), MapTextureCache.ArgbWalkable)
    assertEquals(reader.getArgb(1, 0), MapTextureCache.ArgbHighGround)
    assertEquals(reader.getArgb(2, 0), MapTextureCache.ArgbRamp)
    assertEquals(reader.getArgb(3, 0), MapTextureCache.ArgbBlocked)

  test("encodeFogPixels encodes Visible, Shroud, and Unexplored states cleanly"):
    val player1: PlayerId = PlayerId(1)
    val marineKind: UnitKindId = UnitKindId(1)
    val marineSpec: UnitSpec = UnitSpec(
      marineKind,
      "Marine",
      Fixed.fromInt(45),
      Fixed.fromInt(4),
      Fixed.Half,
      1,
      MovementLayer.Ground,
      sightRange = Fixed.fromInt(2),
    )
    val entities: IntMap[EntityBase] = IntMap(
      1 -> EntityBase(marineSpec, player1, Transform(Vec2.fromInts(1, 1), Fixed.Zero, Fixed.Half)),
    )
    val openMap: StaticMap = StaticMap.open(10, 10)
    val vision1: VisionGrid = VisionGrid.update(None, openMap, player1, entities)
    // Move unit away so (1,1) transitions Visible -> Shroud while (9,9) stays Unexplored
    val movedEntities: IntMap[EntityBase] = IntMap(
      1 -> EntityBase(marineSpec, player1, Transform(Vec2.fromInts(5, 5), Fixed.Zero, Fixed.Half)),
    )
    val vision2: VisionGrid = VisionGrid.update(Some(vision1), openMap, player1, movedEntities)

    val buf: Array[Int] = new Array[Int](100)
    MapTextureCache.encodeFogPixels(vision2, buf)
    assertEquals(buf(5 * 10 + 5), MapTextureCache.ArgbVisibleFog)
    assertEquals(buf(1 * 10 + 1), MapTextureCache.ArgbShroudFog)
    assertEquals(buf(9 * 10 + 9), MapTextureCache.ArgbUnexploredFog)

end MapTextureCacheSuite
