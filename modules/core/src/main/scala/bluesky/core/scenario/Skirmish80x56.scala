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
  inline val DefaultSeed = Scenario.DefaultSeed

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

  override val rules: GameRules = GameRules.fromSpecs(StandardUnits.Specs, arenaMap)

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
