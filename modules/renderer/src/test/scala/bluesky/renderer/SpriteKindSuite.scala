package bluesky.renderer

import bluesky.core.math.Fixed
import bluesky.core.model.{ MovementLayer, UnitKindId, UnitSpec, WeaponSpec }
import munit.FunSuite

final class SpriteKindSuite extends FunSuite:

  test("SpriteKind.fromSpec classifies every starter unit and building archetype"):
    val worker: UnitSpec = UnitSpec(
      UnitKindId(1),
      "Worker",
      Fixed.fromInt(45),
      Fixed.fromInt(4),
      Fixed.Half,
      1,
      MovementLayer.Ground,
      isWorker = true,
    )
    val marine: UnitSpec =
      UnitSpec(UnitKindId(2), "Marine", Fixed.fromInt(45), Fixed.fromInt(4), Fixed.Half, 1, MovementLayer.Ground)
    val scout: UnitSpec =
      UnitSpec(UnitKindId(3), "Scout", Fixed.fromInt(75), Fixed.fromInt(6), Fixed.Half, 2, MovementLayer.Air)
    val tank: UnitSpec = UnitSpec(
      UnitKindId(4),
      "Artillery Tank",
      Fixed.fromInt(160),
      Fixed.fromInt(3),
      Fixed.One,
      3,
      MovementLayer.Ground,
      weapon = Some(WeaponSpec(Fixed.fromInt(28), Fixed.fromInt(8), 32, Fixed.fromInt(12), Fixed.fromInt(2))),
    )
    val base: UnitSpec = UnitSpec(
      UnitKindId(10),
      "Command Base",
      Fixed.fromInt(500),
      Fixed.Zero,
      Fixed.fromInt(2),
      0,
      MovementLayer.Ground,
      footprintTiles = 4,
      isDropoff = true,
    )
    val barracks: UnitSpec = UnitSpec(
      UnitKindId(11),
      "Barracks",
      Fixed.fromInt(350),
      Fixed.Zero,
      Fixed.fromInt(2),
      0,
      MovementLayer.Ground,
      footprintTiles = 3,
    )
    val depot: UnitSpec = UnitSpec(
      UnitKindId(12),
      "Supply Depot",
      Fixed.fromInt(250),
      Fixed.Zero,
      Fixed.One,
      0,
      MovementLayer.Ground,
      footprintTiles = 2,
    )
    val factory: UnitSpec = UnitSpec(
      UnitKindId(13),
      "Factory",
      Fixed.fromInt(400),
      Fixed.Zero,
      Fixed.fromInt(2),
      0,
      MovementLayer.Ground,
      footprintTiles = 3,
    )
    val customUnit: UnitSpec =
      UnitSpec(UnitKindId(20), "Zealot", Fixed.fromInt(100), Fixed.fromInt(5), Fixed.Half, 2, MovementLayer.Ground)
    val customBldg: UnitSpec = UnitSpec(
      UnitKindId(21),
      "Watchtower",
      Fixed.fromInt(250),
      Fixed.Zero,
      Fixed.One,
      0,
      MovementLayer.Ground,
      footprintTiles = 2,
    )

    assertEquals(SpriteKind.fromSpec(worker).tag, SpriteKind.TagWorker)
    assertEquals(SpriteKind.fromSpec(marine).tag, SpriteKind.TagMarine)
    assertEquals(SpriteKind.fromSpec(scout).tag, SpriteKind.TagScout)
    assertEquals(SpriteKind.fromSpec(tank).tag, SpriteKind.TagArtilleryTank)
    assertEquals(SpriteKind.fromSpec(base).tag, SpriteKind.TagCommandBase)
    assertEquals(SpriteKind.fromSpec(barracks).tag, SpriteKind.TagBarracks)
    assertEquals(SpriteKind.fromSpec(depot).tag, SpriteKind.TagSupplyDepot)
    assertEquals(SpriteKind.fromSpec(factory).tag, SpriteKind.TagFactory)
    assertEquals(SpriteKind.fromSpec(customUnit).tag, SpriteKind.TagGenericUnit)
    assertEquals(SpriteKind.fromSpec(customBldg).tag, SpriteKind.TagGenericBuilding)

end SpriteKindSuite
