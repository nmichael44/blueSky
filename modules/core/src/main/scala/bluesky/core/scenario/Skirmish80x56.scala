package bluesky.core.scenario

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.*
import bluesky.core.sim.*
import bluesky.core.util.VectorConcat
import bluesky.core.world.{ StaticMap, Tile }
import scala.collection.immutable.IntMap

/** Compact 1v1 symmetric skirmish arena (`80x56`) with main bases, expansions, and full starter tech. */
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
  private inline val P1MineralTileX = 4
  private inline val FirstMineralY = 24
  private inline val MineralSpacing = 2
  private inline val P1MainGeyserTileX = 6
  private inline val NorthMainGeyserTileY = 20
  private inline val SouthMainGeyserTileY = 35
  private inline val P1ExpansionMineralStartX = 11
  private inline val NorthExpansionMineralY = 3
  private inline val SouthExpansionMineralY = 52
  private inline val P1ExpansionGeyserTileX = 8
  private inline val NorthExpansionGeyserY = 5
  private inline val SouthExpansionGeyserY = 49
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
  private inline val P1BarracksTileX = 16
  private inline val BarracksTileY = 33
  private inline val P1WorkerTileX = 6
  private inline val FirstWorkerTileY = 26
  private inline val P1MarineStartTileX = 14
  private inline val FirstMarineTileY = 22
  private inline val P1ScoutStartTileX = 8
  private inline val ScoutTileY = 37
  private inline val P1TankTileX = 18
  private inline val FirstTankTileY = 26
  private inline val TankSpacingY = 3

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

  private def mirrorTileX(tileX: Int): Int =
    ArenaWidth - 1 - tileX
  end mirrorTileX

  private def tileCenter(tileX: Int, tileY: Int): Vec2 =
    Vec2(Fixed.fromInt(tileX) + Fixed.Half, Fixed.fromInt(tileY) + Fixed.Half)
  end tileCenter

  private def spawnResource(kind: ResourceKind, tileX: Int, tileY: Int, amount: Int): PlayerCommand =
    PlayerCommand(Tick.Zero, PlayerId.Neutral, CommandPayload.SpawnResourceNode(kind, tileCenter(tileX, tileY), amount))
  end spawnResource

  /** Spawns a geyser in the middle of tile `(tileX, tileY)`, so that a refinery fits exactly on it. */
  private def spawnGeyser(tileX: Int, tileY: Int): PlayerCommand =
    spawnResource(ResourceKind.Gas, tileX, tileY, GasGeyserAmount)
  end spawnGeyser

  private def spawnUnitAtTile(owner: PlayerId, kind: UnitKindId, tileX: Int, tileY: Int): PlayerCommand =
    PlayerCommand(Tick.Zero, owner, CommandPayload.SpawnUnit(kind, tileCenter(tileX, tileY)))
  end spawnUnitAtTile

  private val initialSpawns: Vector[PlayerCommand] =
    val p2MineralTileX: Int = mirrorTileX(P1MineralTileX)
    val p2MainGeyserTileX: Int = mirrorTileX(P1MainGeyserTileX)
    val p2ExpansionGeyserTileX: Int = mirrorTileX(P1ExpansionGeyserTileX)

    val p1Minerals: Vector[PlayerCommand] = Vector.tabulate(MineralPatchCount): i =>
      spawnResource(ResourceKind.Minerals, P1MineralTileX, FirstMineralY + i * MineralSpacing, MineralPatchAmount)

    val p1Gas: Vector[PlayerCommand] = Vector(
      spawnGeyser(P1MainGeyserTileX, NorthMainGeyserTileY),
      spawnGeyser(P1MainGeyserTileX, SouthMainGeyserTileY),
    )

    val p2Minerals: Vector[PlayerCommand] = Vector.tabulate(MineralPatchCount): i =>
      spawnResource(ResourceKind.Minerals, p2MineralTileX, FirstMineralY + i * MineralSpacing, MineralPatchAmount)

    val p2Gas: Vector[PlayerCommand] = Vector(
      spawnGeyser(p2MainGeyserTileX, NorthMainGeyserTileY),
      spawnGeyser(p2MainGeyserTileX, SouthMainGeyserTileY),
    )

    val p1Expansions: Vector[PlayerCommand] =
      val northMin: Vector[PlayerCommand] = Vector.tabulate(MineralPatchCount): i =>
        spawnResource(
          ResourceKind.Minerals,
          P1ExpansionMineralStartX + i * MineralSpacing,
          NorthExpansionMineralY,
          MineralPatchAmount,
        )
      val southMin: Vector[PlayerCommand] = Vector.tabulate(MineralPatchCount): i =>
        spawnResource(
          ResourceKind.Minerals,
          P1ExpansionMineralStartX + i * MineralSpacing,
          SouthExpansionMineralY,
          MineralPatchAmount,
        )
      val expGas: Vector[PlayerCommand] = Vector(
        spawnGeyser(P1ExpansionGeyserTileX, NorthExpansionGeyserY),
        spawnGeyser(P1ExpansionGeyserTileX, SouthExpansionGeyserY),
      )
      VectorConcat.concat(northMin, southMin, expGas)

    val p2Expansions: Vector[PlayerCommand] =
      val northMin: Vector[PlayerCommand] = Vector.tabulate(MineralPatchCount): i =>
        spawnResource(
          ResourceKind.Minerals,
          mirrorTileX(P1ExpansionMineralStartX + i * MineralSpacing),
          NorthExpansionMineralY,
          MineralPatchAmount,
        )
      val southMin: Vector[PlayerCommand] = Vector.tabulate(MineralPatchCount): i =>
        spawnResource(
          ResourceKind.Minerals,
          mirrorTileX(P1ExpansionMineralStartX + i * MineralSpacing),
          SouthExpansionMineralY,
          MineralPatchAmount,
        )
      val expGas: Vector[PlayerCommand] = Vector(
        spawnGeyser(p2ExpansionGeyserTileX, NorthExpansionGeyserY),
        spawnGeyser(p2ExpansionGeyserTileX, SouthExpansionGeyserY),
      )
      VectorConcat.concat(northMin, southMin, expGas)

    val p1Buildings: Vector[PlayerCommand] = Vector(
      PlayerCommand(Tick.Zero, Player1, CommandPayload.SpawnUnit(baseKind, Vec2.fromInts(P1BaseTileX, P1BaseTileY))),
      spawnUnitAtTile(Player1, barracksKind, P1BarracksTileX, BarracksTileY),
    )

    val p1Workers: Vector[PlayerCommand] = Vector.tabulate(InitialWorkers): i =>
      spawnUnitAtTile(Player1, workerKind, P1WorkerTileX, FirstWorkerTileY + i)

    val p1Marines: Vector[PlayerCommand] = Vector.tabulate(InitialMarines): i =>
      val x: Int = P1MarineStartTileX + (i % SquadCols)
      val y: Int = FirstMarineTileY + (i / SquadCols)
      spawnUnitAtTile(Player1, marineKind, x, y)

    val p1Scouts: Vector[PlayerCommand] = Vector.tabulate(InitialScouts): i =>
      spawnUnitAtTile(Player1, scoutKind, P1ScoutStartTileX + i, ScoutTileY)

    val p1Tanks: Vector[PlayerCommand] = Vector.tabulate(InitialTanks): i =>
      spawnUnitAtTile(Player1, tankKind, P1TankTileX, FirstTankTileY + i * TankSpacingY)

    val p2Buildings: Vector[PlayerCommand] = Vector(
      PlayerCommand(Tick.Zero, Player2, CommandPayload.SpawnUnit(baseKind, Vec2.fromInts(P2BaseTileX, P2BaseTileY))),
      spawnUnitAtTile(Player2, barracksKind, mirrorTileX(P1BarracksTileX), BarracksTileY),
    )

    val p2Workers: Vector[PlayerCommand] = Vector.tabulate(InitialWorkers): i =>
      spawnUnitAtTile(Player2, workerKind, mirrorTileX(P1WorkerTileX), FirstWorkerTileY + i)

    val p2Marines: Vector[PlayerCommand] = Vector.tabulate(InitialMarines): i =>
      val x: Int = mirrorTileX(P1MarineStartTileX + (i % SquadCols))
      val y: Int = FirstMarineTileY + (i / SquadCols)
      spawnUnitAtTile(Player2, marineKind, x, y)

    val p2Scouts: Vector[PlayerCommand] = Vector.tabulate(InitialScouts): i =>
      spawnUnitAtTile(Player2, scoutKind, mirrorTileX(P1ScoutStartTileX + i), ScoutTileY)

    val p2Tanks: Vector[PlayerCommand] = Vector.tabulate(InitialTanks): i =>
      spawnUnitAtTile(Player2, tankKind, mirrorTileX(P1TankTileX), FirstTankTileY + i * TankSpacingY)

    val resourceSpawns: Vector[PlayerCommand] =
      VectorConcat.concat(p1Minerals, p1Gas, p2Minerals, p2Gas, p1Expansions, p2Expansions)
    val p1Spawns: Vector[PlayerCommand] =
      VectorConcat.concat(p1Buildings, p1Workers, p1Marines, p1Scouts, p1Tanks)
    val p2Spawns: Vector[PlayerCommand] =
      VectorConcat.concat(p2Buildings, p2Workers, p2Marines, p2Scouts, p2Tanks)
    VectorConcat.concat(resourceSpawns, p1Spawns, p2Spawns)

  override def buildInitialState(seed: Long): GameState =
    val middleY: Int = FirstMineralY + (MineralPatchCount / 2) * MineralSpacing
    Scenario.buildMatchState(
      seed = seed,
      players = Vector(
        PlayerState(Player1, InitialMinerals, InitialGas, 0, InitialSupplyCap, 0),
        PlayerState(Player2, InitialMinerals, InitialGas, 0, InitialSupplyCap, 0),
      ),
      initialSpawns = initialSpawns,
      openingGatherTargets = Vector(
        Player1 -> tileCenter(P1MineralTileX, middleY),
        Player2 -> tileCenter(mirrorTileX(P1MineralTileX), middleY),
      ),
      rules = rules,
    )
  end buildInitialState

end Skirmish80x56
