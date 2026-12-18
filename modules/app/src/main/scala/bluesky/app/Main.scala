package bluesky.app

import bluesky.ai.{ BotConfig, SkirmishBot }
import bluesky.core.math.Vec2
import bluesky.core.model.{ GameState, PlayerId }
import bluesky.core.scenario.{ Scenario, ScenarioRegistry, Skirmish80x56 }
import bluesky.core.sim.StateHash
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
  private val player1: PlayerId = PlayerId(1)
  private val player2: PlayerId = PlayerId(2)

  private def resolveScenario(scenarioId: String): IO[Scenario] =
    ScenarioRegistry.find(scenarioId) match
      case Some(scenario) => IO.pure(scenario)
      case None =>
        val available: String = ScenarioRegistry.availableIds.mkString(", ")
        IO.raiseError(IllegalArgumentException(s"Unknown scenario '$scenarioId'. Available: $available"))
  end resolveScenario

  private def cameraForPlayer(scenario: Scenario, playerId: PlayerId): Camera =
    val focus: Vec2 = scenario.homeBaseFor(playerId)
    Camera.centeredOn(
      focusX = focus.x.toDouble,
      focusY = focus.y.toDouble,
      mapWidth = scenario.rules.map.width,
      mapHeight = scenario.rules.map.height,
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
        val program: IO[Unit] = (mode.tag: @switch) match
          case LaunchMode.TagLocalSkirmish =>
            val local: LaunchMode.LocalSkirmish = mode.asInstanceOf[LaunchMode.LocalSkirmish]
            resolveScenario(local.scenarioId).flatMap(runLocalSkirmish)
          case LaunchMode.TagHostRoom =>
            val host: LaunchMode.HostRoom = mode.asInstanceOf[LaunchMode.HostRoom]
            runNetworkedHost(host)
          case LaunchMode.TagJoinRoom =>
            val join: LaunchMode.JoinRoom = mode.asInstanceOf[LaunchMode.JoinRoom]
            runNetworkedJoin(join)
          case other =>
            IO.raiseError(IllegalStateException(s"Unhandled LaunchMode tag: $other"))

        program
          .as(ExitCode.Success)
          .handleErrorWith(err => IO.consoleForIO.errorln(s"Startup failed: ${err.getMessage}").as(ExitCode.Error))
  end run

  private def runLocalSkirmish(scenario: Scenario): IO[Unit] =
    val startState: GameState = scenario.buildInitialState(Skirmish80x56.DefaultSeed)
    val redBotConfig: BotConfig = BotConfig(
      playerId = player2,
      attackTargetFallback = scenario.homeBaseFor(player1),
    )
    for
      queue <- LocalCommandQueue.create[IO]
      recorder <- RecordingCommandSource.wrap[IO](Skirmish80x56.DefaultSeed, queue)
      engine <- SimulationEngine.createParallel[IO](startState, scenario.rules, recorder)
      redBot = SkirmishBot[IO](redBotConfig, scenario.rules, engine, queue)
      simFiber <- engine.runForever.start
      aiFiber <- redBot.runUntilMatchEnds.start
      _ <- JavaFxClient
        .run[IO](
          engine = engine,
          submitCommand = queue.submit,
          rules = scenario.rules,
          controlledPlayer = player1,
          initialCamera = cameraForPlayer(scenario, player1),
          windowTitle = s"BlueSky RTS — ${scenario.name} (Player 1 vs AI)",
        )
        .guarantee(aiFiber.cancel >> simFiber.cancel)
      finalState <- engine.currentState
      replayLog <- recorder.snapshotLog
      deterministic: Boolean = ReplayVerifier.verify(startState, scenario.rules, replayLog, finalState)
      _ <- IO.println(
        s"Match finished at tick ${finalState.tick.value} | " +
          s"Recorded ${replayLog.commandCount} commands | Replay bit-identical: $deterministic",
      )
    yield ()
  end runLocalSkirmish

  private def runNetworkedHost(cfg: LaunchMode.HostRoom): IO[Unit] =
    resolveScenario(cfg.scenarioId).flatMap: scenario =>
      RelayClient.connect[IO](cfg.serverAddress, cfg.playerName, scenario.rulesHash).use: lobby =>
        for
          code <- lobby.createRoom(scenario.id, scenario.maxPlayers)
          _ <- IO.println(s"Connected to ${cfg.serverAddress} as '${cfg.playerName}'")
          _ <- IO.println(s"Created room: ${code.value}  (waiting for opponent to join with --join ${code.value})")
          _ <- lobby.setReady(true)
          netSource <- lobby.awaitMatchStart
          _ <- runNetworkedMatch(netSource, cfg.playerName)
        yield ()
  end runNetworkedHost

  private def runNetworkedJoin(cfg: LaunchMode.JoinRoom): IO[Unit] =
    resolveScenario(cfg.scenarioId).flatMap: scenario =>
      RelayClient.connect[IO](cfg.serverAddress, cfg.playerName, scenario.rulesHash).use: lobby =>
        for
          _ <- IO.println(
            s"Connected to ${cfg.serverAddress} as '${cfg.playerName}', joining room ${cfg.roomCode.value}...",
          )
          _ <- lobby.joinRoom(cfg.roomCode)
          _ <- lobby.setReady(true)
          netSource <- lobby.awaitMatchStart
          _ <- runNetworkedMatch(netSource, cfg.playerName)
        yield ()
  end runNetworkedJoin

  private def runNetworkedMatch(netSource: NetworkCommandSource[IO], playerName: String): IO[Unit] =
    val session: MatchSessionInfo = netSource.session
    resolveScenario(session.scenarioId).flatMap: scenario =>
      val startState: GameState = scenario.buildInitialState(session.seed)
      val title: String =
        s"BlueSky RTS — Room ${session.roomCode.value} | Player ${session.localPlayerId.value} ($playerName)"
      for
        _ <- IO.println(
          s"Match started in room ${session.roomCode.value} (${scenario.id}) | " +
            s"You are Player ${session.localPlayerId.value} | seed=${session.seed} " +
            s"inputDelay=${session.inputDelayTicks} ticks",
        )
        engine <- SimulationEngine.createParallel[IO](
          initialState = startState,
          rules = scenario.rules,
          commandSource = netSource,
          onStateAdvanced = Some(netSource.onStateAdvanced),
        )
        simFiber <- engine.runForever.handleError(_ => ()).start
        _ <- JavaFxClient
          .run[IO](
            engine = engine,
            submitCommand = netSource.submit,
            rules = scenario.rules,
            controlledPlayer = session.localPlayerId,
            networkStatus = Some(netSource.status),
            initialCamera = cameraForPlayer(scenario, session.localPlayerId),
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
