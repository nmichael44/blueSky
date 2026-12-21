package bluesky.core.model

/** Canonical `UnitKindId` identifiers for BlueSky's built-in unit and building specs. */
object UnitKinds:
  val Worker: UnitKindId = UnitKindId(1)
  val Marine: UnitKindId = UnitKindId(2)
  val Scout: UnitKindId = UnitKindId(3)
  val ArtilleryTank: UnitKindId = UnitKindId(4)
  val CommandBase: UnitKindId = UnitKindId(10)
  val Barracks: UnitKindId = UnitKindId(11)
  val SupplyDepot: UnitKindId = UnitKindId(12)
  val Factory: UnitKindId = UnitKindId(13)
end UnitKinds
