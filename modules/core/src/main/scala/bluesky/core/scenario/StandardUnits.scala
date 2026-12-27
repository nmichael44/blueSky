package bluesky.core.scenario

import bluesky.core.math.Fixed
import bluesky.core.model.*

/** Shared starter faction unit and building specifications used across BlueSky skirmish scenarios. */
object StandardUnits:
  private inline val WorkerHp = 45
  private inline val MarineHp = 45
  private inline val ScoutHp = 75
  private inline val TankHp = 160
  private inline val BaseHp = 500
  private inline val BarracksHp = 350
  private inline val DepotHp = 250
  private inline val FactoryHp = 420
  private inline val RefineryHp = 300
  private inline val WorkerSpeed = 3
  private inline val MarineSpeed = 4
  private inline val ScoutSpeed = 6
  private inline val TankSpeed = 3
  private inline val WorkerCost = 50
  private inline val MarineCost = 50
  private inline val ScoutMineralCost = 100
  private inline val ScoutGasCost = 25
  private inline val TankMineralCost = 150
  private inline val TankGasCost = 75
  private inline val BaseMineralCost = 400
  private inline val BarracksMineralCost = 150
  private inline val DepotMineralCost = 100
  private inline val FactoryMineralCost = 150
  private inline val FactoryGasCost = 50
  private inline val RefineryMineralCost = 75
  // Build and train times in ticks at 20 Hz (Tick.TicksPerSecond)
  private inline val WorkerBuildTicks = 160
  private inline val MarineBuildTicks = 240
  private inline val ScoutBuildTicks = 400
  private inline val TankBuildTicks = 480
  private inline val BaseBuildTicks = 1000
  private inline val BarracksBuildTicks = 560
  private inline val DepotBuildTicks = 300
  private inline val FactoryBuildTicks = 640
  private inline val RefineryBuildTicks = 360
  private inline val BaseSupplyProvided = 40
  private inline val DepotSupplyProvided = 12
  private inline val BaseFootprint = 4
  private inline val BarracksFootprint = 3
  private inline val DepotFootprint = 2
  private inline val FactoryFootprint = 3
  private inline val RefineryFootprint = 3

  val Specs: Vector[UnitSpec] = Vector(
    UnitSpec(
      kind = UnitKinds.Worker,
      name = "Worker",
      maxHp = Fixed.fromInt(WorkerHp),
      moveSpeed = Fixed.fromInt(WorkerSpeed),
      radius = Fixed.fromRatio(1L, 3L),
      supplyCost = 1,
      layer = MovementLayer.Ground,
      mineralCost = WorkerCost,
      buildTicks = WorkerBuildTicks,
      isWorker = true,
    ),
    UnitSpec(
      kind = UnitKinds.Marine,
      name = "Marine",
      maxHp = Fixed.fromInt(MarineHp),
      moveSpeed = Fixed.fromInt(MarineSpeed),
      radius = Fixed.fromRatio(3L, 8L),
      supplyCost = 1,
      layer = MovementLayer.Ground,
      mineralCost = MarineCost,
      buildTicks = MarineBuildTicks,
      weapon = Some(WeaponSpec(damage = Fixed.fromInt(6), range = Fixed.fromInt(5), cooldownTicks = 12)),
      sightRange = Fixed.fromInt(8),
    ),
    UnitSpec(
      kind = UnitKinds.Scout,
      name = "Scout",
      maxHp = Fixed.fromInt(ScoutHp),
      moveSpeed = Fixed.fromInt(ScoutSpeed),
      radius = Fixed.fromRatio(2L, 5L),
      supplyCost = 2,
      layer = MovementLayer.Air,
      mineralCost = ScoutMineralCost,
      gasCost = ScoutGasCost,
      buildTicks = ScoutBuildTicks,
      weapon = Some(
        WeaponSpec(
          damage = Fixed.fromInt(10),
          range = Fixed.fromInt(6),
          cooldownTicks = 16,
          projectileSpeed = Fixed.fromInt(16),
        ),
      ),
      sightRange = Fixed.fromInt(10),
    ),
    UnitSpec(
      kind = UnitKinds.ArtilleryTank,
      name = "Artillery Tank",
      maxHp = Fixed.fromInt(TankHp),
      moveSpeed = Fixed.fromInt(TankSpeed),
      radius = Fixed.fromRatio(3L, 4L),
      supplyCost = 3,
      layer = MovementLayer.Ground,
      mineralCost = TankMineralCost,
      gasCost = TankGasCost,
      buildTicks = TankBuildTicks,
      weapon = Some(
        WeaponSpec(
          damage = Fixed.fromInt(28),
          range = Fixed.fromInt(8),
          cooldownTicks = 32,
          projectileSpeed = Fixed.fromInt(12),
          splashRadius = Fixed.fromInt(2),
          acquisitionRange = Fixed.fromInt(9),
        ),
      ),
      sightRange = Fixed.fromInt(10),
    ),
    UnitSpec(
      kind = UnitKinds.CommandBase,
      name = "Command Base",
      maxHp = Fixed.fromInt(BaseHp),
      moveSpeed = Fixed.Zero,
      radius = Fixed.fromInt(2),
      supplyCost = 0,
      layer = MovementLayer.Ground,
      mineralCost = BaseMineralCost,
      buildTicks = BaseBuildTicks,
      supplyProvided = BaseSupplyProvided,
      footprintTiles = BaseFootprint,
      isDropoff = true,
      trainableKinds = Vector(UnitKinds.Worker),
    ),
    UnitSpec(
      kind = UnitKinds.Barracks,
      name = "Barracks",
      maxHp = Fixed.fromInt(BarracksHp),
      moveSpeed = Fixed.Zero,
      radius = Fixed.fromRatio(3L, 2L),
      supplyCost = 0,
      layer = MovementLayer.Ground,
      mineralCost = BarracksMineralCost,
      buildTicks = BarracksBuildTicks,
      footprintTiles = BarracksFootprint,
      trainableKinds = Vector(UnitKinds.Marine),
    ),
    UnitSpec(
      kind = UnitKinds.SupplyDepot,
      name = "Supply Depot",
      maxHp = Fixed.fromInt(DepotHp),
      moveSpeed = Fixed.Zero,
      radius = Fixed.One,
      supplyCost = 0,
      layer = MovementLayer.Ground,
      mineralCost = DepotMineralCost,
      buildTicks = DepotBuildTicks,
      supplyProvided = DepotSupplyProvided,
      footprintTiles = DepotFootprint,
    ),
    UnitSpec(
      kind = UnitKinds.Factory,
      name = "Factory",
      maxHp = Fixed.fromInt(FactoryHp),
      moveSpeed = Fixed.Zero,
      radius = Fixed.fromRatio(3L, 2L),
      supplyCost = 0,
      layer = MovementLayer.Ground,
      mineralCost = FactoryMineralCost,
      gasCost = FactoryGasCost,
      buildTicks = FactoryBuildTicks,
      footprintTiles = FactoryFootprint,
      prerequisites = Vector(UnitKinds.Barracks),
      trainableKinds = Vector(UnitKinds.ArtilleryTank, UnitKinds.Scout),
    ),
    UnitSpec(
      kind = UnitKinds.Refinery,
      name = "Refinery",
      maxHp = Fixed.fromInt(RefineryHp),
      moveSpeed = Fixed.Zero,
      radius = Fixed.fromRatio(3L, 2L),
      supplyCost = 0,
      layer = MovementLayer.Ground,
      mineralCost = RefineryMineralCost,
      buildTicks = RefineryBuildTicks,
      footprintTiles = RefineryFootprint,
      isRefinery = true,
    ),
  )

end StandardUnits
