package bluesky.core.scenario

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.*
import bluesky.core.sim.*
import bluesky.core.world.{ StaticMap, Tile }
import scala.collection.immutable.IntMap

/** Default 1v1 symmetric skirmish arena (`80x56`) with main bases, natural/third expansions, and full starter tech. */
object Skirmish80x56 extends Scenario:
  inline val ScenarioId = "skirmish-80x56"
  inline val ArenaWidth = 80
  inline val ArenaHeight = 56
  inline val DefaultSeed = 2026L

  private inline val TwoPlayers = 2
  private inline val CenterWallStartX = 39
  private inline val CenterWallEndX = 40
  private inline val NorthGapStartY = 8
  private inline val NorthGapEndY = 13
  private inline val MidGapStartY = 25
  private inline val MidGapEndY = 30
  private inline val SouthGapStartY = 42
  private inline val SouthGapEndY = 47
  private inline val LeftRidgeX = 23
  private inline val RightRidgeX = 56
  private inline val BaseRidgeStartY = 17
  private inline val BaseRidgeEndY = 38
  private inline val BaseRampStartY = 25
  private inline val BaseRampEndY = 30
  private inline val HighGroundElevation = 1

  private inline val WorkerHp = 45
  private inline val MarineHp = 45
  private inline val ScoutHp = 75
  private inline val TankHp = 160
  private inline val BaseHp = 500
  private inline val BarracksHp = 350
  private inline val DepotHp = 250
  private inline val FactoryHp = 420
  private inline val RefineryHp = 300
  private inline val WorkerSpeed = 4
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
  private inline val WorkerBuildTicks = 60
  private inline val MarineBuildTicks = 80
  private inline val ScoutBuildTicks = 100
  private inline val TankBuildTicks = 140
  private inline val BaseBuildTicks = 360
  private inline val BarracksBuildTicks = 240
  private inline val DepotBuildTicks = 160
  private inline val FactoryBuildTicks = 280
  private inline val RefineryBuildTicks = 200
  private inline val BaseSupplyProvided = 40
  private inline val DepotSupplyProvided = 12
  private inline val BaseFootprint = 4
  private inline val BarracksFootprint = 3
  private inline val DepotFootprint = 2
  private inline val FactoryFootprint = 3
  private inline val RefineryFootprint = 3
  private inline val MineralPatchAmount = 1500
  private inline val GasGeyserAmount = 2000
  private inline val MineralPatchCount = 5
  private inline val P1MineralX = 3
  private inline val P2MineralX = 77
  private inline val FirstMineralY = 24
  private inline val MineralSpacing = 2
  private inline val InitialWorkers = 4
  private inline val InitialMarines = 10
  private inline val InitialScouts = 4
  private inline val InitialTanks = 2
  private inline val SquadCols = 5
  private inline val InitialMinerals = 200
  private inline val InitialGas = 75
  private inline val InitialSupplyCap = 0
  private inline val P1BaseTileX = 10
  private inline val P1BaseTileY = 28
  private inline val P2BaseTileX = 70
  private inline val P2BaseTileY = 28

  val Player1: PlayerId = PlayerId(1)
  val Player2: PlayerId = PlayerId(2)

  private val workerKind: UnitKindId = UnitKinds.Worker
  private val marineKind: UnitKindId = UnitKinds.Marine
  private val scoutKind: UnitKindId = UnitKinds.Scout
  private val tankKind: UnitKindId = UnitKinds.ArtilleryTank
  private val baseKind: UnitKindId = UnitKinds.CommandBase
  private val barracksKind: UnitKindId = UnitKinds.Barracks
  private val depotKind: UnitKindId = UnitKinds.SupplyDepot
  private val factoryKind: UnitKindId = UnitKinds.Factory
  private val refineryKind: UnitKindId = UnitKinds.Refinery

  override val id: String = ScenarioId
  override val name: String = "Symmetric Skirmish (80x56)"
  override val maxPlayers: Int = TwoPlayers

  override val basePositions: IntMap[Vec2] = IntMap(
    Player1.value -> Vec2.fromInts(P1BaseTileX, P1BaseTileY),
    Player2.value -> Vec2.fromInts(P2BaseTileX, P2BaseTileY),
  )

  private val arenaMap: StaticMap =
    StaticMap.fromBuilder(ArenaWidth, ArenaHeight): (x, y) =>
      val inCenterWall: Boolean = x >= CenterWallStartX && x <= CenterWallEndX
      val inNorthGap: Boolean = y >= NorthGapStartY && y <= NorthGapEndY
      val inMidGap: Boolean = y >= MidGapStartY && y <= MidGapEndY
      val inSouthGap: Boolean = y >= SouthGapStartY && y <= SouthGapEndY
      val inBaseSideX: Boolean = x < LeftRidgeX || x > RightRidgeX
      val inBaseRidgeX: Boolean = x == LeftRidgeX || x == RightRidgeX
      val inBaseInnerY: Boolean = y > BaseRidgeStartY && y < BaseRidgeEndY
      val onBaseCapY: Boolean = y == BaseRidgeStartY || y == BaseRidgeEndY
      val inBaseRamp: Boolean = y >= BaseRampStartY && y <= BaseRampEndY

      if inCenterWall then
        if inNorthGap || inMidGap || inSouthGap then Tile.Ramp
        else Tile.Wall
      else if (inBaseSideX || inBaseRidgeX) && onBaseCapY then
        Tile.wallAt(HighGroundElevation)
      else if inBaseRidgeX && inBaseInnerY then
        if inBaseRamp then Tile.rampAt(HighGroundElevation)
        else Tile.wallAt(HighGroundElevation)
      else if inBaseSideX && inBaseInnerY then
        Tile.openAt(HighGroundElevation)
      else Tile.Open

  override val rules: GameRules = GameRules.fromSpecs(
    specs = Seq(
      UnitSpec(
        kind = workerKind,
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
        kind = marineKind,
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
        kind = scoutKind,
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
        kind = tankKind,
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
        kind = baseKind,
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
        trainableKinds = Vector(workerKind),
      ),
      UnitSpec(
        kind = barracksKind,
        name = "Barracks",
        maxHp = Fixed.fromInt(BarracksHp),
        moveSpeed = Fixed.Zero,
        radius = Fixed.fromRatio(3L, 2L),
        supplyCost = 0,
        layer = MovementLayer.Ground,
        mineralCost = BarracksMineralCost,
        buildTicks = BarracksBuildTicks,
        footprintTiles = BarracksFootprint,
        trainableKinds = Vector(marineKind),
      ),
      UnitSpec(
        kind = depotKind,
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
        kind = factoryKind,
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
        prerequisites = Vector(barracksKind),
        trainableKinds = Vector(tankKind, scoutKind),
      ),
      UnitSpec(
        kind = refineryKind,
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
    ),
    map = arenaMap,
  )

  override val rulesHash: Long = StateHash.rulesHash(rules)

  private def spawnResource(kind: ResourceKind, x: Int, y: Int, amount: Int): PlayerCommand =
    PlayerCommand(Tick.Zero, PlayerId.Neutral, CommandPayload.SpawnResourceNode(kind, Vec2.fromInts(x, y), amount))
  end spawnResource

  /** Spawns a geyser in the middle of tile `(tileX, tileY)`, so that a refinery fits exactly on it. */
  private def spawnGeyser(tileX: Int, tileY: Int): PlayerCommand =
    val center: Vec2 = Vec2(Fixed.fromInt(tileX) + Fixed.Half, Fixed.fromInt(tileY) + Fixed.Half)
    PlayerCommand(
      Tick.Zero,
      PlayerId.Neutral,
      CommandPayload.SpawnResourceNode(ResourceKind.Gas, center, GasGeyserAmount),
    )
  end spawnGeyser

  private val initialSpawns: Vector[PlayerCommand] =
    val p1Minerals: Vector[PlayerCommand] = Vector.tabulate(MineralPatchCount): i =>
      spawnResource(ResourceKind.Minerals, P1MineralX, FirstMineralY + i * MineralSpacing, MineralPatchAmount)

    val p1Gas: Vector[PlayerCommand] = Vector(
      spawnGeyser(5, 22),
      spawnGeyser(5, 33),
    )

    val p2Minerals: Vector[PlayerCommand] = Vector.tabulate(MineralPatchCount): i =>
      spawnResource(ResourceKind.Minerals, P2MineralX, FirstMineralY + i * MineralSpacing, MineralPatchAmount)

    val p2Gas: Vector[PlayerCommand] = Vector(
      spawnGeyser(74, 22),
      spawnGeyser(74, 33),
    )

    val p1Expansions: Vector[PlayerCommand] =
      val northMin: Vector[PlayerCommand] = Vector.tabulate(MineralPatchCount): i =>
        spawnResource(ResourceKind.Minerals, 11 + i * 2, 3, MineralPatchAmount)
      val southMin: Vector[PlayerCommand] = Vector.tabulate(MineralPatchCount): i =>
        spawnResource(ResourceKind.Minerals, 11 + i * 2, 52, MineralPatchAmount)
      val expGas: Vector[PlayerCommand] = Vector(
        spawnGeyser(8, 5),
        spawnGeyser(8, 49),
      )
      northMin ++ southMin ++ expGas

    val p2Expansions: Vector[PlayerCommand] =
      val northMin: Vector[PlayerCommand] = Vector.tabulate(MineralPatchCount): i =>
        spawnResource(ResourceKind.Minerals, 61 + i * 2, 3, MineralPatchAmount)
      val southMin: Vector[PlayerCommand] = Vector.tabulate(MineralPatchCount): i =>
        spawnResource(ResourceKind.Minerals, 61 + i * 2, 52, MineralPatchAmount)
      val expGas: Vector[PlayerCommand] = Vector(
        spawnGeyser(71, 5),
        spawnGeyser(71, 49),
      )
      northMin ++ southMin ++ expGas

    val p1Buildings: Vector[PlayerCommand] = Vector(
      PlayerCommand(Tick.Zero, Player1, CommandPayload.SpawnUnit(baseKind, Vec2.fromInts(P1BaseTileX, P1BaseTileY))),
      PlayerCommand(Tick.Zero, Player1, CommandPayload.SpawnUnit(barracksKind, Vec2.fromInts(16, 33))),
    )

    val p1Workers: Vector[PlayerCommand] = Vector.tabulate(InitialWorkers): i =>
      PlayerCommand(Tick.Zero, Player1, CommandPayload.SpawnUnit(workerKind, Vec2.fromInts(6, 26 + i)))

    val p1Marines: Vector[PlayerCommand] = Vector.tabulate(InitialMarines): i =>
      val x: Int = 14 + (i % SquadCols)
      val y: Int = 22 + (i / SquadCols)
      PlayerCommand(Tick.Zero, Player1, CommandPayload.SpawnUnit(marineKind, Vec2.fromInts(x, y)))

    val p1Scouts: Vector[PlayerCommand] = Vector.tabulate(InitialScouts): i =>
      PlayerCommand(Tick.Zero, Player1, CommandPayload.SpawnUnit(scoutKind, Vec2.fromInts(8 + i, 37)))

    val p1Tanks: Vector[PlayerCommand] = Vector.tabulate(InitialTanks): i =>
      PlayerCommand(Tick.Zero, Player1, CommandPayload.SpawnUnit(tankKind, Vec2.fromInts(18, 26 + i * 3)))

    val p2Buildings: Vector[PlayerCommand] = Vector(
      PlayerCommand(Tick.Zero, Player2, CommandPayload.SpawnUnit(baseKind, Vec2.fromInts(P2BaseTileX, P2BaseTileY))),
      PlayerCommand(Tick.Zero, Player2, CommandPayload.SpawnUnit(barracksKind, Vec2.fromInts(64, 33))),
    )

    val p2Workers: Vector[PlayerCommand] = Vector.tabulate(InitialWorkers): i =>
      PlayerCommand(Tick.Zero, Player2, CommandPayload.SpawnUnit(workerKind, Vec2.fromInts(74, 26 + i)))

    val p2Marines: Vector[PlayerCommand] = Vector.tabulate(InitialMarines): i =>
      val x: Int = 62 + (i % SquadCols)
      val y: Int = 22 + (i / SquadCols)
      PlayerCommand(Tick.Zero, Player2, CommandPayload.SpawnUnit(marineKind, Vec2.fromInts(x, y)))

    val p2Scouts: Vector[PlayerCommand] = Vector.tabulate(InitialScouts): i =>
      PlayerCommand(Tick.Zero, Player2, CommandPayload.SpawnUnit(scoutKind, Vec2.fromInts(69 + i, 37)))

    val p2Tanks: Vector[PlayerCommand] = Vector.tabulate(InitialTanks): i =>
      PlayerCommand(Tick.Zero, Player2, CommandPayload.SpawnUnit(tankKind, Vec2.fromInts(62, 26 + i * 3)))

    p1Minerals ++ p1Gas ++ p2Minerals ++ p2Gas ++ p1Expansions ++ p2Expansions ++
      p1Buildings ++ p1Workers ++ p1Marines ++ p1Scouts ++ p1Tanks ++
      p2Buildings ++ p2Workers ++ p2Marines ++ p2Scouts ++ p2Tanks

  /** Sends every starting worker of `player` to the middle patch of its main mineral line, as SC2 does. */
  private def openingGather(state: GameState, player: PlayerId, mineralX: Int): PlayerCommand =
    val middle: Vec2 = Vec2.fromInts(mineralX, FirstMineralY + (MineralPatchCount / 2) * MineralSpacing)
    val patchId: EntityId = state.resources.keysIterator
      .map(EntityId(_))
      .find(id => state.entityOf(id).exists(_.transform.position == middle))
      .getOrElse(throw IllegalStateException(s"No middle mineral patch for player ${player.value}"))
    val workerIds: Vector[EntityId] = state.entities.iterator
      .collect:
        case (rawId, base) if base.owner == player && base.spec.isWorker => EntityId(rawId)
      .toVector
    PlayerCommand(
      Tick.Zero,
      player,
      CommandPayload.IssueOrder(workerIds, UnitOrder.Gather(patchId), queued = false),
    )
  end openingGather

  override def buildInitialState(seed: Long): GameState =
    val empty: GameState = GameState.initial(
      seed = seed,
      players = Vector(
        PlayerState(Player1, InitialMinerals, InitialGas, 0, InitialSupplyCap, 0),
        PlayerState(Player2, InitialMinerals, InitialGas, 0, InitialSupplyCap, 0),
      ),
    )
    val (spawnDeltas, _) = CommandPhase.run(empty, initialSpawns, rules)
    val (withUnits, _) = Reducer.applyDeltas(empty, spawnDeltas, rules)
    val openingOrders: Vector[PlayerCommand] =
      Vector(openingGather(withUnits, Player1, P1MineralX), openingGather(withUnits, Player2, P2MineralX))
    val (orderDeltas, _) = CommandPhase.run(withUnits, openingOrders, rules)
    val (withOrders, _) = Reducer.applyDeltas(withUnits, orderDeltas, rules)
    val (spatialDeltas, _) = SpatialPhase.run(withOrders, rules)
    val (withSpatial, _) = Reducer.applyDeltas(withOrders, spatialDeltas, rules)
    val (visionDeltas, _) = VisionPhase.run(withSpatial, rules)
    val (readyState, _) = Reducer.applyDeltas(withSpatial, visionDeltas, rules)
    readyState
  end buildInitialState

end Skirmish80x56
