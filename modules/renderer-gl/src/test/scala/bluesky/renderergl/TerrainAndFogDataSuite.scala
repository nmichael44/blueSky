package bluesky.renderergl

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.*
import bluesky.core.world.{ StaticMap, Tile, VisionGrid }
import munit.FunSuite
import scala.annotation.switch
import scala.collection.immutable.IntMap

final class TerrainAndFogDataSuite extends FunSuite:

  test("TerrainData encodes Walkable, HighGround, Ramp, and Wall tiles into RGBA bytes"):
    val map: StaticMap = StaticMap.fromBuilder(4, 1): (x, _) =>
      (x: @switch) match
        case 0 => Tile.Open
        case 1 => Tile.openAt(1)
        case 2 => Tile.Ramp
        case _ => Tile.Wall

    val bytes: Array[Byte] = TerrainData.encodeRgbaBytes(map)
    assertEquals(bytes.length, 4 * TerrainData.ChannelsPerTile)
    // Tile 0: Walkable, elevation 0
    assertEquals(bytes(0) & 0xff, TerrainData.WalkableCode)
    assertEquals(bytes(1) & 0xff, 0)
    // Tile 1: Walkable, elevation 1 -> 128
    assertEquals(bytes(4) & 0xff, TerrainData.WalkableCode)
    assertEquals(bytes(5) & 0xff, 128)
    // Tile 2: Ramp
    assertEquals(bytes(8) & 0xff, TerrainData.RampCode)
    // Tile 3: Wall
    assertEquals(bytes(12) & 0xff, TerrainData.BlockedCode)
    assertEquals(bytes(15) & 0xff, 255)

    // Water tile encodes WaterCode
    val waterMap: StaticMap = StaticMap.fromBuilder(2, 1)((x, _) => if x == 0 then Tile.Water else Tile.Open)
    val waterBytes: Array[Byte] = TerrainData.encodeRgbaBytes(waterMap)
    assertEquals(waterBytes(0) & 0xff, TerrainData.WaterCode)
    assertEquals(waterBytes(4) & 0xff, TerrainData.WalkableCode)

  test("FogTextureData encodes Visible, Shroud, and Unexplored states cleanly"):
    val p1: PlayerId = PlayerId(1)
    val spec: UnitSpec = UnitSpec(
      UnitKinds.Marine,
      "Marine",
      Fixed.fromInt(45),
      Fixed.fromInt(4),
      Fixed.Half,
      1,
      MovementLayer.Ground,
      sightRange = Fixed.fromInt(2),
    )
    val openMap: StaticMap = StaticMap.open(10, 10)
    val e1: IntMap[EntityBase] =
      IntMap(1 -> EntityBase(spec, p1, Transform(Vec2.fromInts(1, 1), Fixed.Zero, Fixed.Half)))
    val e2: IntMap[EntityBase] =
      IntMap(1 -> EntityBase(spec, p1, Transform(Vec2.fromInts(5, 5), Fixed.Zero, Fixed.Half)))
    val v1: VisionGrid = VisionGrid.update(None, openMap, p1, e1)
    val v2: VisionGrid = VisionGrid.update(Some(v1), openMap, p1, e2)

    val out: Array[Byte] = new Array[Byte](100)
    FogTextureData.encodeInto(v2, out)
    assertEquals(out(5 * 10 + 5) & 0xff, FogTextureData.VisibleValue)
    assertEquals(out(1 * 10 + 1) & 0xff, FogTextureData.ShroudValue)
    assertEquals(out(9 * 10 + 9) & 0xff, FogTextureData.UnexploredValue)

end TerrainAndFogDataSuite
