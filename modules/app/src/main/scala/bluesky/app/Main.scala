package bluesky.app

import bluesky.ai.{ BotConfig, SkirmishBot }
import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.*
import bluesky.core.sim.*
import bluesky.core.world.{ StaticMap, Tile }
import bluesky.engine.*
import bluesky.renderer.{ Camera, JavaFxClient }
import cats.effect.{ ExitCode, IO, IOApp }
import cats.syntax.applicativeError.*
import scala.annotation.switch

/** BlueSky RTS client entry point supporting both local AI skirmish and Relay Server 1v1 multiplayer.
  *
  * Local skirmish: `sbt "app/run"`
  * Host 1v1 room:  `sbt "app/run --server 127.0.0.1:7777 --create --name Alice"`
  * Join 1v1 room:  `sbt "app/run --server 127.0.0.1:7777 --join <CODE> --name Bob"`
  */
object Main extends IOApp:
  private inline val ScenarioId = "skirmish-80x56"
  private inline val MatchSeed = 2026L
  private inline val TwoPlayers = 2
  private inline val ArenaWidth = 80
  private inline val ArenaHeight = 56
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
  private inline val WorkerHp = 45
  private inline val MarineHp = 45
  private inline val ScoutHp = 75
  private inline val TankHp = 160
  private inline val BaseHp = 500
  private inline val BarracksHp = 350
  private inline val DepotHp = 250
  private inline val FactoryHp = 420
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
  private inline val WorkerBuildTicks = 60
  private inline val MarineBuildTicks = 80
  private inline val ScoutBuildTicks = 100
  private inline val TankBuildTicks = 140
  private inline val BaseBuildTicks = 200
  private inline val BarracksBuildTicks = 120
  private inline val DepotBuildTicks = 80
  private inline val FactoryBuildTicks = 160
  private inline val BaseSupplyProvided = 40
  private inline val DepotSupplyProvided = 12
  private inline val BaseFootprint = 4
  private inline val BarracksFootprint = 3
  private inline val DepotFootprint = 2
  private inline val FactoryFootprint = 3
  private inline val MineralPatchAmount = 1500
  private inline val GasGeyserAmount = 2000
  private inline val MineralPatchCount = 5
  private inline val InitialWorkers = 4
  private inline val InitialMarines = 10
  private inline val InitialScouts = 4
  private inline val InitialTanks = 2
  private inline val SquadCols = 5
  private inline val InitialMinerals = 200
  private inline val InitialGas = 75
  private inline val InitialSupplyCap = 0
  private inline val Zero = 0
  private inline val P1BaseX = 10.0
  private inline val P1BaseY = 28.0
  private inline val P2BaseX = 70.0
  private inline val P2BaseY = 28.0

  private val player1: PlayerId = PlayerId(1)
  private val player2: PlayerId = PlayerId(2)
  private val workerKind: UnitKindId = UnitKindId(1)
  private val marineKind: UnitKindId = UnitKindId(2)
  private val scoutKind: UnitKindId = UnitKindId(3)
  private val tankKind: UnitKindId = UnitKindId(4)
  private val baseKind: UnitKindId = UnitKindId(10)
  private val barracksKind: UnitKindId = UnitKindId(11)
  private val depotKind: UnitKindId = UnitKindId(12)
  private val factoryKind: UnitKindId = UnitKindId(13)

  private val demoMap: StaticMap =
    StaticMap.fromBuilder(ArenaWidth, ArenaHeight): (x, y) =>
      val inCenterWall: Boolean = x >= CenterWallStartX && x <= CenterWallEndX
      val inNorthGap: Boolean = y >= NorthGapStartY && y <= NorthGapEndY
      val inMidGap: Boolean = y >= MidGapStartY && y <= MidGapEndY
      val inSouthGap: Boolean = y >= SouthGapStartY && y <= SouthGapEndY
      val inBaseRidgeX: Boolean = x == LeftRidgeX || x == RightRidgeX
      val inBaseRidgeY: Boolean = y >= BaseRidgeStartY && y <= BaseRidgeEndY
      val inBaseRamp: Boolean = y >= BaseRampStartY && y <= BaseRampEndY

      if inCenterWall then
        if inNorthGap || inMidGap || inSouthGap then Tile.Ramp
        else Tile.Wall
      else if inBaseRidgeX && inBaseRidgeY then
        if inBaseRamp then Tile.Ramp
        else Tile.Wall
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
        mineralCost = ScoutMineralCost,
        gasCost = ScoutGasCost,
        buildTicks = ScoutBuildTicks,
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
        mineralCost = TankMineralCost,
        gasCost = TankGasCost,
        buildTicks = TankBuildTicks,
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
    ),
    map = demoMap,
  )

  private val demoRulesHash: Long = StateHash.rulesHash(demoRules)

  private val initialSpawns: Vector[PlayerCommand] =
    // Main base resources (Player 1 left, Player 2 right)
    val p1Minerals: Vector[PlayerCommand] = (Zero until MineralPatchCount).map: i =>
      PlayerCommand(Tick.Zero, PlayerId.Neutral, CommandPayload.SpawnResourceNode(ResourceKind.Minerals, Vec2.fromInts(3, 24 + i * 2), MineralPatchAmount))
    .toVector

    val p1Gas: Vector[PlayerCommand] = Vector(
      PlayerCommand(Tick.Zero, PlayerId.Neutral, CommandPayload.SpawnResourceNode(ResourceKind.Gas, Vec2.fromInts(5, 22), GasGeyserAmount)),
      PlayerCommand(Tick.Zero, PlayerId.Neutral, CommandPayload.SpawnResourceNode(ResourceKind.Gas, Vec2.fromInts(5, 34), GasGeyserAmount)),
    )

    val p2Minerals: Vector[PlayerCommand] = (Zero until MineralPatchCount).map: i =>
      PlayerCommand(Tick.Zero, PlayerId.Neutral, CommandPayload.SpawnResourceNode(ResourceKind.Minerals, Vec2.fromInts(77, 24 + i * 2), MineralPatchAmount))
    .toVector

    val p2Gas: Vector[PlayerCommand] = Vector(
      PlayerCommand(Tick.Zero, PlayerId.Neutral, CommandPayload.SpawnResourceNode(ResourceKind.Gas, Vec2.fromInts(75, 22), GasGeyserAmount)),
      PlayerCommand(Tick.Zero, PlayerId.Neutral, CommandPayload.SpawnResourceNode(ResourceKind.Gas, Vec2.fromInts(75, 34), GasGeyserAmount)),
    )

    // Natural & third expansion mineral/gas sites (north & south on both halves)
    val p1Expansions: Vector[PlayerCommand] =
      val northMin: Vector[PlayerCommand] = (Zero until MineralPatchCount).map: i =>
        PlayerCommand(Tick.Zero, PlayerId.Neutral, CommandPayload.SpawnResourceNode(ResourceKind.Minerals, Vec2.fromInts(11 + i * 2, 3), MineralPatchAmount))
      .toVector
      val southMin: Vector[PlayerCommand] = (Zero until MineralPatchCount).map: i =>
        PlayerCommand(Tick.Zero, PlayerId.Neutral, CommandPayload.SpawnResourceNode(ResourceKind.Minerals, Vec2.fromInts(11 + i * 2, 52), MineralPatchAmount))
      .toVector
      val expGas: Vector[PlayerCommand] = Vector(
        PlayerCommand(Tick.Zero, PlayerId.Neutral, CommandPayload.SpawnResourceNode(ResourceKind.Gas, Vec2.fromInts(8, 5), GasGeyserAmount)),
        PlayerCommand(Tick.Zero, PlayerId.Neutral, CommandPayload.SpawnResourceNode(ResourceKind.Gas, Vec2.fromInts(8, 50), GasGeyserAmount)),
      )
      northMin ++ southMin ++ expGas

    val p2Expansions: Vector[PlayerCommand] =
      val northMin: Vector[PlayerCommand] = (Zero until MineralPatchCount).map: i =>
        PlayerCommand(Tick.Zero, PlayerId.Neutral, CommandPayload.SpawnResourceNode(ResourceKind.Minerals, Vec2.fromInts(61 + i * 2, 3), MineralPatchAmount))
      .toVector
      val southMin: Vector[PlayerCommand] = (Zero until MineralPatchCount).map: i =>
        PlayerCommand(Tick.Zero, PlayerId.Neutral, CommandPayload.SpawnResourceNode(ResourceKind.Minerals, Vec2.fromInts(61 + i * 2, 52), MineralPatchAmount))
      .toVector
      val expGas: Vector[PlayerCommand] = Vector(
        PlayerCommand(Tick.Zero, PlayerId.Neutral, CommandPayload.SpawnResourceNode(ResourceKind.Gas, Vec2.fromInts(72, 5), GasGeyserAmount)),
        PlayerCommand(Tick.Zero, PlayerId.Neutral, CommandPayload.SpawnResourceNode(ResourceKind.Gas, Vec2.fromInts(72, 50), GasGeyserAmount)),
      )
      northMin ++ southMin ++ expGas

    val p1Buildings: Vector[PlayerCommand] = Vector(
      PlayerCommand(Tick.Zero, player1, CommandPayload.SpawnUnit(baseKind, Vec2.fromInts(10, 28))),
      PlayerCommand(Tick.Zero, player1, CommandPayload.SpawnUnit(barracksKind, Vec2.fromInts(16, 33))),
    )

    val p1Workers: Vector[PlayerCommand] = (Zero until InitialWorkers).map: i =>
      PlayerCommand(Tick.Zero, player1, CommandPayload.SpawnUnit(workerKind, Vec2.fromInts(6, 26 + i)))
    .toVector

    val p1Marines: Vector[PlayerCommand] = (Zero until InitialMarines).map: i =>
      val x: Int = 14 + (i % SquadCols)
      val y: Int = 22 + (i / SquadCols)
      PlayerCommand(Tick.Zero, player1, CommandPayload.SpawnUnit(marineKind, Vec2.fromInts(x, y)))
    .toVector

    val p1Scouts: Vector[PlayerCommand] = (Zero until InitialScouts).map: i =>
      PlayerCommand(Tick.Zero, player1, CommandPayload.SpawnUnit(scoutKind, Vec2.fromInts(8 + i, 37)))
    .toVector

    val p1Tanks: Vector[PlayerCommand] = (Zero until InitialTanks).map: i =>
      PlayerCommand(Tick.Zero, player1, CommandPayload.SpawnUnit(tankKind, Vec2.fromInts(18, 26 + i * 3)))
    .toVector

    val p2Buildings: Vector[PlayerCommand] = Vector(
      PlayerCommand(Tick.Zero, player2, CommandPayload.SpawnUnit(baseKind, Vec2.fromInts(70, 28))),
      PlayerCommand(Tick.Zero, player2, CommandPayload.SpawnUnit(barracksKind, Vec2.fromInts(64, 33))),
    )

    val p2Workers: Vector[PlayerCommand] = (Zero until InitialWorkers).map: i =>
      PlayerCommand(Tick.Zero, player2, CommandPayload.SpawnUnit(workerKind, Vec2.fromInts(74, 26 + i)))
    .toVector

    val p2Marines: Vector[PlayerCommand] = (Zero until InitialMarines).map: i =>
      val x: Int = 62 + (i % SquadCols)
      val y: Int = 22 + (i / SquadCols)
      PlayerCommand(Tick.Zero, player2, CommandPayload.SpawnUnit(marineKind, Vec2.fromInts(x, y)))
    .toVector

    val p2Scouts: Vector[PlayerCommand] = (Zero until InitialScouts).map: i =>
      PlayerCommand(Tick.Zero, player2, CommandPayload.SpawnUnit(scoutKind, Vec2.fromInts(69 + i, 37)))
    .toVector

    val p2Tanks: Vector[PlayerCommand] = (Zero until InitialTanks).map: i =>
      PlayerCommand(Tick.Zero, player2, CommandPayload.SpawnUnit(tankKind, Vec2.fromInts(62, 26 + i * 3)))
    .toVector

    p1Minerals ++ p1Gas ++ p2Minerals ++ p2Gas ++ p1Expansions ++ p2Expansions ++
      p1Buildings ++ p1Workers ++ p1Marines ++ p1Scouts ++ p1Tanks ++
      p2Buildings ++ p2Workers ++ p2Marines ++ p2Scouts ++ p2Tanks

  /** Deterministically constructs the identical tick-0 symmetric starting board from `seed`. */
  private def buildSymmetricInitialState(seed: Long): GameState =
    val empty: GameState = GameState.initial(
      seed = seed,
      players = Vector(
        PlayerState(player1, InitialMinerals, InitialGas, Zero, InitialSupplyCap),
        PlayerState(player2, InitialMinerals, InitialGas, Zero, InitialSupplyCap),
      ),
    )
    val (spawnDeltas, _) = CommandPhase.run(empty, initialSpawns, demoRules)
    val (withUnits, _) = Reducer.applyDeltas(empty, spawnDeltas, demoRules)
    val (spatialDeltas, _) = SpatialPhase.run(withUnits, demoRules)
    val (withSpatial, _) = Reducer.applyDeltas(withUnits, spatialDeltas, demoRules)
    val (visionDeltas, _) = VisionPhase.run(withSpatial, demoRules)
    val (readyState, _) = Reducer.applyDeltas(withSpatial, visionDeltas, demoRules)
    readyState
  end buildSymmetricInitialState

  private val redBotConfig: BotConfig = BotConfig(
    playerId = player2,
    attackTargetFallback = Vec2.fromInts(10, 28),
  )

  private def cameraForPlayer(playerId: PlayerId): Camera =
    val (focusX, focusY) = if playerId == player2 then (P2BaseX, P2BaseY) else (P1BaseX, P1BaseY)
    Camera.centeredOn(
      focusX = focusX,
      focusY = focusY,
      mapWidth = ArenaWidth,
      mapHeight = ArenaHeight,
      viewportWidth = JavaFxClient.InitialWidth,
      viewportHeight = JavaFxClient.InitialHeight,
      topInsetPx = JavaFxClient.HudBarHeight,
    )
  end cameraForPlayer

  override def run(args: List[String]): IO[ExitCode] =
    ClientCliConfig.parse(args) match
      case Left(err) =>
        IO.consoleForIO.errorln(s"Invalid arguments: $err").as(ExitCode.Error)
      case Right(mode) =>
        (mode.tag: @switch) match
          case LaunchMode.TagLocalSkirmish =>
            runLocalSkirmish.as(ExitCode.Success)
          case LaunchMode.TagHostRoom =>
            val host: LaunchMode.HostRoom = mode.asInstanceOf[LaunchMode.HostRoom]
            runNetworkedHost(host).as(ExitCode.Success)
          case LaunchMode.TagJoinRoom =>
            val join: LaunchMode.JoinRoom = mode.asInstanceOf[LaunchMode.JoinRoom]
            runNetworkedJoin(join).as(ExitCode.Success)
          case other =>
            IO.raiseError(IllegalStateException(s"Unhandled LaunchMode tag: $other"))
  end run

  private val runLocalSkirmish: IO[Unit] =
    val startState: GameState = buildSymmetricInitialState(MatchSeed)
    for
      queue <- LocalCommandQueue.create[IO]
      recorder <- RecordingCommandSource.wrap[IO](MatchSeed, queue)
      engine <- SimulationEngine.createParallel[IO](startState, demoRules, recorder)
      redBot = SkirmishBot[IO](redBotConfig, demoRules, engine, queue)
      simFiber <- engine.runForever.start
      aiFiber <- redBot.runUntilMatchEnds.start
      _ <- JavaFxClient
        .run[IO](
          engine = engine,
          submitCommand = queue.submit,
          rules = demoRules,
          controlledPlayer = player1,
          initialCamera = cameraForPlayer(player1),
          windowTitle = "BlueSky RTS — Local Skirmish (Player 1 vs AI)",
        )
        .guarantee(aiFiber.cancel >> simFiber.cancel)
      finalState <- engine.currentState
      replayLog <- recorder.snapshotLog
      deterministic: Boolean = ReplayVerifier.verify(startState, demoRules, replayLog, finalState)
      _ <- IO.println(
        s"Match finished at tick ${finalState.tick.value} | Recorded ${replayLog.commandCount} commands | Replay bit-identical: $deterministic",
      )
    yield ()
  end runLocalSkirmish

  private def runNetworkedHost(cfg: LaunchMode.HostRoom): IO[Unit] =
    RelayClient.connect[IO](cfg.serverAddress, cfg.playerName, demoRulesHash).use: lobby =>
      for
        code <- lobby.createRoom(ScenarioId, TwoPlayers)
        _ <- IO.println(s"Connected to ${cfg.serverAddress} as '${cfg.playerName}'")
        _ <- IO.println(s"Created room: ${code.value}  (waiting for opponent to join with --join ${code.value})")
        _ <- lobby.setReady(true)
        netSource <- lobby.awaitMatchStart
        _ <- runNetworkedMatch(netSource, cfg.playerName)
      yield ()
  end runNetworkedHost

  private def runNetworkedJoin(cfg: LaunchMode.JoinRoom): IO[Unit] =
    RelayClient.connect[IO](cfg.serverAddress, cfg.playerName, demoRulesHash).use: lobby =>
      for
        _ <- IO.println(s"Connected to ${cfg.serverAddress} as '${cfg.playerName}', joining room ${cfg.roomCode.value}...")
        _ <- lobby.joinRoom(cfg.roomCode)
        _ <- lobby.setReady(true)
        netSource <- lobby.awaitMatchStart
        _ <- runNetworkedMatch(netSource, cfg.playerName)
      yield ()
  end runNetworkedJoin

  private def runNetworkedMatch(netSource: NetworkCommandSource[IO], playerName: String): IO[Unit] =
    val session: MatchSessionInfo = netSource.session
    val startState: GameState = buildSymmetricInitialState(session.seed)
    val title: String =
      s"BlueSky RTS — Room ${session.roomCode.value} | Player ${session.localPlayerId.value} ($playerName)"
    for
      _ <- IO.println(
        s"Match started in room ${session.roomCode.value} | You are Player ${session.localPlayerId.value} | " +
          s"seed=${session.seed} inputDelay=${session.inputDelayTicks} ticks",
      )
      engine <- SimulationEngine.createParallel[IO](
        initialState = startState,
        rules = demoRules,
        commandSource = netSource,
        onStateAdvanced = Some(netSource.onStateAdvanced),
      )
      simFiber <- engine.runForever.handleError(_ => ()).start
      _ <- JavaFxClient
        .run[IO](
          engine = engine,
          submitCommand = netSource.submit,
          rules = demoRules,
          controlledPlayer = session.localPlayerId,
          networkStatus = Some(netSource.status),
          initialCamera = cameraForPlayer(session.localPlayerId),
          windowTitle = title,
        )
        .guarantee(simFiber.cancel)
      finalState <- engine.currentState
      _ <- IO.println(
        s"Multiplayer match ended at tick ${finalState.tick.value} | StateHash=${StateHash.compute(finalState)}",
      )
    yield ()
  end runNetworkedMatch

end Main
