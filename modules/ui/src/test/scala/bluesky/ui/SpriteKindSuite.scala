package bluesky.ui

import bluesky.core.math.Fixed
import bluesky.core.model.{ GameRules, MovementLayer, UnitKindId, UnitKinds, UnitSpec }
import bluesky.core.scenario.Skirmish80x56
import bluesky.core.world.StaticMap
import munit.FunSuite
import scala.collection.immutable.IntMap

final class SpriteKindSuite extends FunSuite:

  test("SpriteKind.resolveAll maps every Skirmish80x56 unit and building strictly by UnitKindId"):
    val resolved: IntMap[SpriteKind] = SpriteKind.resolveAll(Skirmish80x56.rules, SpriteKind.DefaultCatalog)
    assertEquals(SpriteKind.require(resolved, UnitKinds.Worker), SpriteKind.Worker)
    assertEquals(SpriteKind.require(resolved, UnitKinds.Marine), SpriteKind.Marine)
    assertEquals(SpriteKind.require(resolved, UnitKinds.Scout), SpriteKind.Scout)
    assertEquals(SpriteKind.require(resolved, UnitKinds.ArtilleryTank), SpriteKind.ArtilleryTank)
    assertEquals(SpriteKind.require(resolved, UnitKinds.CommandBase), SpriteKind.CommandBase)
    assertEquals(SpriteKind.require(resolved, UnitKinds.Barracks), SpriteKind.Barracks)
    assertEquals(SpriteKind.require(resolved, UnitKinds.SupplyDepot), SpriteKind.SupplyDepot)
    assertEquals(SpriteKind.require(resolved, UnitKinds.Factory), SpriteKind.Factory)
    assertEquals(SpriteKind.require(resolved, UnitKinds.Refinery), SpriteKind.Refinery)

  test("SpriteKind resolution ignores display names completely"):
    val renamedTank: UnitSpec = UnitSpec(
      kind = UnitKinds.ArtilleryTank,
      name = "Completely Unrelated Name",
      maxHp = Fixed.fromInt(160),
      moveSpeed = Fixed.fromInt(3),
      radius = Fixed.fromRatio(3L, 4L),
      supplyCost = 3,
      layer = MovementLayer.Ground,
    )
    val rules: GameRules = GameRules.fromSpecs(Seq(renamedTank), StaticMap.open(16, 16))
    val resolved: IntMap[SpriteKind] = SpriteKind.resolveAll(rules, SpriteKind.DefaultCatalog)
    assertEquals(SpriteKind.require(resolved, UnitKinds.ArtilleryTank), SpriteKind.ArtilleryTank)

  test("SpriteKind.resolveAll and require fail fast when a UnitKindId is unmapped"):
    val unmappedKind: UnitKindId = UnitKindId(99)
    val unmappedSpec: UnitSpec = UnitSpec(
      kind = unmappedKind,
      name = "Zealot",
      maxHp = Fixed.fromInt(100),
      moveSpeed = Fixed.fromInt(5),
      radius = Fixed.Half,
      supplyCost = 2,
      layer = MovementLayer.Ground,
    )
    val rules: GameRules = GameRules.fromSpecs(Seq(unmappedSpec), StaticMap.open(16, 16))

    val resolveErr: IllegalStateException =
      intercept[IllegalStateException](SpriteKind.resolveAll(rules, SpriteKind.DefaultCatalog))
    assert(resolveErr.getMessage.nn.contains("UnitKindId(99)"))

    val requireErr: IllegalStateException =
      intercept[IllegalStateException](SpriteKind.require(SpriteKind.DefaultCatalog, unmappedKind))
    assert(requireErr.getMessage.nn.contains("UnitKindId(99)"))

end SpriteKindSuite
