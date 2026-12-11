package bluesky.app

import bluesky.ai.{ BotConfig, SkirmishBot }
import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.*
import bluesky.core.sim.{ CommandPayload, PlayerCommand }
import bluesky.core.world.{ StaticMap, Tile }
import bluesky.engine.{ LocalCommandQueue, RecordingCommandSource, ReplayVerifier, SimulationEngine }
import bluesky.renderer.JavaFxClient
import cats.effect.{ IO, IOApp }
import cats.syntax.foldable.*

object Main extends IOApp.Simple:

  private inline val MatchSeed = 2026L
  private inline val ArenaWidth = 40
  private inline val ArenaHeight = 28
  private inline val CenterWallX = 20
  private inline val TopGapStartY = 6
  private inline val TopGapEndY = 9
  private inline val BottomGapStartY = 18
  private inline val BottomGapEndY = 21
  private inline val WorkerHp = 45
  private inline val MarineHp = 45
  private inline val ScoutHp = 75
  private inline val TankHp = 160
  private inline val BaseHp = 500
  private inline val BarracksHp = 350
  private inline val WorkerSpeed = 4
  private inline val MarineSpeed = 4
  private inline val ScoutSpeed = 6
  private inline val TankSpeed = 3
  private inline val WorkerCost = 50
  private inline val MarineCost = 50
  private inline val WorkerBuildTicks = 60
  private inline val MarineBuildTicks = 80
  private inline val BaseSupplyProvided = 25
  private inline val BaseFootprint = 4
  private inline val BarracksFootprint = 3
  private inline val MineralPatchAmount = 1500
  private inline val GasGeyserAmount = 2000
  private inline val MineralPatchCount = 5
  private inline val InitialWorkers = 4
  private inline val Player1Marines = 10
  private inline val Player1Scouts = 4
  private inline val Player1Tanks = 2
  private inline val Player2Marines = 12
  private inline val SquadCols = 5
  private inline val InitialMinerals = 150
  private inline val InitialSupplyCap = 0

  private val player1: PlayerId = PlayerId(1)
  private val player2: PlayerId = PlayerId(2)
  private val workerKind: UnitKindId = UnitKindId(1)
  private val marineKind: UnitKindId = UnitKindId(2)
  private val scoutKind: UnitKindId = UnitKindId(3)
  private val tankKind: UnitKindId = UnitKindId(4)
  private val baseKind: UnitKindId = UnitKindId(10)
  private val barracksKind: UnitKindId = UnitKindId(11)

  private val demoMap: StaticMap =
    StaticMap.fromBuilder(ArenaWidth, ArenaHeight): (x, y) =>
      val inTopGap: Boolean = y >= TopGapStartY && y <= TopGapEndY
      val inBottomGap: Boolean = y >= BottomGapStartY && y <= BottomGapEndY
      if x == CenterWallX && !inTopGap && !inBottomGap then Tile.Wall
      else if x == CenterWallX then Tile.Ramp
      else Tile.Open

  private val demoRules: GameRules = GameRules.fromSpecs(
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
        weapon = Some(WeaponSpec(damage = Fixed.fromInt(10), range = Fixed.fromInt(6), cooldownTicks = 16, projectileSpeed = Fixed.fromInt(16))),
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
        weapon = Some(WeaponSpec(damage = Fixed.fromInt(28), range = Fixed.fromInt(8), cooldownTicks = 32, projectileSpeed = Fixed.fromInt(12), splashRadius = Fixed.fromInt(2), acquisitionRange = Fixed.fromInt(9))),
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
        footprintTiles = BarracksFootprint,
        trainableKinds = Vector(marineKind),
      ),
    ),
    map = demoMap,
  )

  private val initialState: GameState =
    GameState.initial(
      seed = MatchSeed,
      players = Vector(
        PlayerState(player1, InitialMinerals, 0, 0, InitialSupplyCap),
        PlayerState(player2, InitialMinerals, 0, 0, InitialSupplyCap),
      ),
    )

  private val initialSpawns: Vector[PlayerCommand] =
    val minerals: Vector[PlayerCommand] = (0 until MineralPatchCount).map: i =>
      PlayerCommand(Tick.Zero, PlayerId.Neutral, CommandPayload.SpawnResourceNode(ResourceKind.Minerals, Vec2.fromInts(2, 6 + i * 2), MineralPatchAmount))
    .toVector

    val gasGeysers: Vector[PlayerCommand] = Vector(
      PlayerCommand(Tick.Zero, PlayerId.Neutral, CommandPayload.SpawnResourceNode(ResourceKind.Gas, Vec2.fromInts(4, 4), GasGeyserAmount)),
      PlayerCommand(Tick.Zero, PlayerId.Neutral, CommandPayload.SpawnResourceNode(ResourceKind.Gas, Vec2.fromInts(4, 16), GasGeyserAmount)),
    )

    val p1Buildings: Vector[PlayerCommand] = Vector(
      PlayerCommand(Tick.Zero, player1, CommandPayload.SpawnUnit(baseKind, Vec2.fromInts(8, 10))),
      PlayerCommand(Tick.Zero, player1, CommandPayload.SpawnUnit(barracksKind, Vec2.fromInts(13, 15))),
    )

    val p1Workers: Vector[PlayerCommand] = (0 until InitialWorkers).map: i =>
      PlayerCommand(Tick.Zero, player1, CommandPayload.SpawnUnit(workerKind, Vec2.fromInts(5, 8 + i)))
    .toVector

    val p1Marines: Vector[PlayerCommand] = (0 until Player1Marines).map: i =>
      val x: Int = 11 + (i % SquadCols)
      val y: Int = 6 + (i / SquadCols)
      PlayerCommand(Tick.Zero, player1, CommandPayload.SpawnUnit(marineKind, Vec2.fromInts(x, y)))
    .toVector

    val p1Scouts: Vector[PlayerCommand] = (0 until Player1Scouts).map: i =>
      PlayerCommand(Tick.Zero, player1, CommandPayload.SpawnUnit(scoutKind, Vec2.fromInts(6 + i, 20)))
    .toVector

    val p1Tanks: Vector[PlayerCommand] = (0 until Player1Tanks).map: i =>
      PlayerCommand(Tick.Zero, player1, CommandPayload.SpawnUnit(tankKind, Vec2.fromInts(14, 9 + i * 3)))
    .toVector

    val p2Minerals: Vector[PlayerCommand] = (0 until MineralPatchCount).map: i =>
      PlayerCommand(Tick.Zero, PlayerId.Neutral, CommandPayload.SpawnResourceNode(ResourceKind.Minerals, Vec2.fromInts(38, 8 + i * 2), MineralPatchAmount))
    .toVector

    val p2Buildings: Vector[PlayerCommand] = Vector(
      PlayerCommand(Tick.Zero, player2, CommandPayload.SpawnUnit(baseKind, Vec2.fromInts(33, 12))),
      PlayerCommand(Tick.Zero, player2, CommandPayload.SpawnUnit(barracksKind, Vec2.fromInts(28, 17))),
    )

    val p2Workers: Vector[PlayerCommand] = (0 until InitialWorkers).map: i =>
      PlayerCommand(Tick.Zero, player2, CommandPayload.SpawnUnit(workerKind, Vec2.fromInts(36, 10 + i)))
    .toVector

    val p2Marines: Vector[PlayerCommand] = (0 until Player2Marines).map: i =>
      val x: Int = 25 + (i % SquadCols)
      val y: Int = 9 + (i / SquadCols)
      PlayerCommand(Tick.Zero, player2, CommandPayload.SpawnUnit(marineKind, Vec2.fromInts(x, y)))
    .toVector

    minerals ++ gasGeysers ++ p2Minerals ++ p1Buildings ++ p1Workers ++ p1Marines ++ p1Scouts ++ p1Tanks ++ p2Buildings ++ p2Workers ++ p2Marines

  private val redBotConfig: BotConfig = BotConfig(
    playerId = player2,
    attackTargetFallback = Vec2.fromInts(8, 10),
  )

  val run: IO[Unit] =
    for
      queue <- LocalCommandQueue.create[IO]
      _ <- initialSpawns.traverse_(queue.submit)
      recorder <- RecordingCommandSource.wrap[IO](MatchSeed, queue)
      engine <- SimulationEngine.createParallel[IO](initialState, demoRules, recorder)
      redBot = SkirmishBot[IO](redBotConfig, demoRules, engine, queue)
      simFiber <- engine.runForever.start
      aiFiber <- redBot.runUntilMatchEnds.start
      _ <- JavaFxClient.run[IO](engine, queue, demoRules, player1).guarantee(aiFiber.cancel >> simFiber.cancel)
      finalState <- engine.currentState
      replayLog <- recorder.snapshotLog
      deterministic: Boolean = ReplayVerifier.verify(initialState, demoRules, replayLog, finalState)
      _ <- IO.println(
        s"Match finished at tick ${finalState.tick.value} | Recorded ${replayLog.commandCount} commands | Replay bit-identical: $deterministic",
      )
    yield ()
  end run

end Main
