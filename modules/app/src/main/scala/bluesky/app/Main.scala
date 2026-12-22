package bluesky.app

import bluesky.ai.{ BotConfig, SkirmishBot }
import bluesky.core.math.Vec2
import bluesky.core.model.{ GameState, PlayerId }
import bluesky.core.scenario.{ Scenario, ScenarioRegistry, Skirmish80x56 }
import bluesky.core.sim.StateHash
import bluesky.engine.*
import bluesky.protocol.ReplayFile
import bluesky.renderer.JavaFxClient
import bluesky.renderergl.{ GlClient, GlHudRenderer }
import bluesky.ui.Camera
import cats.effect.{ ExitCode, IO, IOApp }
import cats.syntax.applicativeError.*
import fs2.concurrent.SignallingRef
import java.nio.file.{ Files, Path }
import scala.annotation.switch

/** BlueSky RTS client entry point supporting local AI skirmishes, Relay Server 1v1, and headless replay verification.
  *
  * Local skirmish:  `sbt "app/run"`  (add `--renderer gl` for OpenGL 4.6, plus `--gl-debug` for driver messages)
  * Host 1v1 room:   `sbt "app/run --server 127.0.0.1:7777 --create --name Alice"`
  * Join 1v1 room:   `sbt "app/run --server 127.0.0.1:7777 --join <CODE> --name Bob"`
  * Verify replay:   `sbt "app/run --verify replays/<match>.bsrep"`
  * Inspect replay:  `sbt "app/run --inspect replays/<match>.bsrep"`
  */
object Main extends IOApp:
  private inline val NanosPerMs = 1_000_000.0
  private val player1: PlayerId = PlayerId(1)
  private val player2: PlayerId = PlayerId(2)
  private val JavaFxViewport: (Double, Double, Double) =
    (JavaFxClient.InitialWidth, JavaFxClient.InitialHeight, JavaFxClient.HudBarHeight)
  private val OpenGlViewport: (Double, Double, Double) =
    (GlClient.InitialWidth.toDouble, GlClient.InitialHeight.toDouble, GlHudRenderer.HudBarHeight)

  private def resolveScenario(scenarioId: String): IO[Scenario] =
    ScenarioRegistry.find(scenarioId) match
      case Some(scenario) => IO.pure(scenario)
      case None =>
        val available: String = ScenarioRegistry.availableIds.mkString(", ")
        IO.raiseError(IllegalArgumentException(s"Unknown scenario '$scenarioId'. Available: $available"))
  end resolveScenario

  private def cameraForPlayer(scenario: Scenario, playerId: PlayerId, renderer: RendererKind): Camera =
    val focus: Vec2 = scenario.homeBaseFor(playerId)
    val (vpW, vpH, topInset) = (renderer.tag: @switch) match
      case RendererKind.JavaFxTag => JavaFxViewport
      case RendererKind.OpenGlTag => OpenGlViewport
      case other                  => throw IllegalStateException(s"Unhandled RendererKind tag: $other")
    Camera.centeredOn(
      focusX = focus.x.toDouble,
      focusY = focus.y.toDouble,
      mapWidth = scenario.rules.map.width,
      mapHeight = scenario.rules.map.height,
      viewportWidth = vpW,
      viewportHeight = vpH,
      topInsetPx = topInset,
    )
  end cameraForPlayer

  private def runRenderer(
    renderer: RendererKind,
    engine: SimulationEngine[IO],
    submitCommand: bluesky.core.sim.PlayerCommand => IO[Unit],
    rules: bluesky.core.model.GameRules,
    controlledPlayer: PlayerId,
    networkStatus: Option[SignallingRef[IO, NetworkStatus]],
    initialCamera: Camera,
    windowTitle: String,
    glDebug: Boolean,
  ): IO[Unit] =
    (renderer.tag: @switch) match
      case RendererKind.JavaFxTag =>
        JavaFxClient.run[IO](
          engine = engine,
          submitCommand = submitCommand,
          rules = rules,
          controlledPlayer = controlledPlayer,
          networkStatus = networkStatus,
          initialCamera = initialCamera,
          windowTitle = windowTitle,
        )
      case RendererKind.OpenGlTag =>
        GlClient.run[IO](
          engine = engine,
          submitCommand = submitCommand,
          rules = rules,
          controlledPlayer = controlledPlayer,
          networkStatus = networkStatus,
          initialCamera = initialCamera,
          windowTitle = windowTitle,
          glDebug = glDebug,
        )
      case other =>
        IO.raiseError(IllegalStateException(s"Unhandled RendererKind tag: $other"))
  end runRenderer

  override def run(args: List[String]): IO[ExitCode] =
    ClientCliConfig.parse(args) match
      case Left(err) =>
        IO.consoleForIO.errorln(s"Invalid arguments: $err").as(ExitCode.Error)
      case Right(mode) =>
        val program: IO[ExitCode] = (mode.tag: @switch) match
          case LaunchMode.LocalSkirmishTag =>
            val local: LaunchMode.LocalSkirmish = mode.asInstanceOf[LaunchMode.LocalSkirmish]
            resolveScenario(local.scenarioId)
              .flatMap(runLocalSkirmish(_, local.replayDir, local.renderer, local.glDebug))
              .as(ExitCode.Success)
          case LaunchMode.HostRoomTag =>
            val host: LaunchMode.HostRoom = mode.asInstanceOf[LaunchMode.HostRoom]
            runNetworkedHost(host).as(ExitCode.Success)
          case LaunchMode.JoinRoomTag =>
            val join: LaunchMode.JoinRoom = mode.asInstanceOf[LaunchMode.JoinRoom]
            runNetworkedJoin(join).as(ExitCode.Success)
          case LaunchMode.VerifyReplayTag =>
            val verify: LaunchMode.VerifyReplay = mode.asInstanceOf[LaunchMode.VerifyReplay]
            runVerifyReplay(verify.replayPath)
          case LaunchMode.InspectReplayTag =>
            val inspect: LaunchMode.InspectReplay = mode.asInstanceOf[LaunchMode.InspectReplay]
            runInspectReplay(inspect.replayPath)
          case other =>
            IO.raiseError(IllegalStateException(s"Unhandled LaunchMode tag: $other"))

        program
          .handleErrorWith(err => IO.consoleForIO.errorln(s"BlueSky stopped: ${err.getMessage}").as(ExitCode.Error))
  end run

  private def runLocalSkirmish(
    scenario: Scenario,
    replayDir: Option[Path],
    renderer: RendererKind,
    glDebug: Boolean,
  ): IO[Unit] =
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
      _ <- runRenderer(
        renderer = renderer,
        engine = engine,
        submitCommand = queue.submit,
        rules = scenario.rules,
        controlledPlayer = player1,
        networkStatus = None,
        initialCamera = cameraForPlayer(scenario, player1, renderer),
        windowTitle = s"BlueSky RTS — ${scenario.name} (Player 1 vs AI)",
        glDebug = glDebug,
      ).guarantee(aiFiber.cancel >> simFiber.cancel)
      finalState <- engine.currentState
      replayLog <- recorder.snapshotLog
      finalHash: Long = StateHash.compute(finalState)
      deterministic: Boolean = ReplayVerifier.verify(startState, scenario.rules, replayLog, finalState)
      _ <- IO.println(
        s"Match finished at tick ${finalState.tick.value} | " +
          s"Recorded ${replayLog.commandCount} commands | Replay bit-identical: $deterministic",
      )
      _ <- saveReplayIfEnabled(replayDir, scenario, replayLog, finalHash, label = "local")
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
          _ <- runNetworkedMatch(netSource, cfg.playerName, cfg.replayDir, cfg.renderer, cfg.glDebug)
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
          _ <- runNetworkedMatch(netSource, cfg.playerName, cfg.replayDir, cfg.renderer, cfg.glDebug)
        yield ()
  end runNetworkedJoin

  private def runNetworkedMatch(
    netSource: NetworkCommandSource[IO],
    playerName: String,
    replayDir: Option[Path],
    renderer: RendererKind,
    glDebug: Boolean,
  ): IO[Unit] =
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
        recorder <- RecordingCommandSource.wrap[IO](session.seed, netSource)
        engine <- SimulationEngine.createParallel[IO](
          initialState = startState,
          rules = scenario.rules,
          commandSource = recorder,
          onStateAdvanced = Some(netSource.onStateAdvanced),
        )
        simFiber <- engine.runForever.handleError(_ => ()).start
        _ <- runRenderer(
          renderer = renderer,
          engine = engine,
          submitCommand = netSource.submit,
          rules = scenario.rules,
          controlledPlayer = session.localPlayerId,
          networkStatus = Some(netSource.status),
          initialCamera = cameraForPlayer(scenario, session.localPlayerId, renderer),
          windowTitle = title,
          glDebug = glDebug,
        ).guarantee(simFiber.cancel)
        finalState <- engine.currentState
        replayLog <- recorder.snapshotLog
        finalHash: Long = StateHash.compute(finalState)
        _ <- IO.println(
          s"Multiplayer match ended at tick ${finalState.tick.value} | StateHash=$finalHash",
        )
        _ <- saveReplayIfEnabled(
          replayDir,
          scenario,
          replayLog,
          finalHash,
          label = s"${session.roomCode.value}-$playerName",
        )
      yield ()
  end runNetworkedMatch

  private def saveReplayIfEnabled(
    replayDir: Option[Path],
    scenario: Scenario,
    replayLog: ReplayLog,
    finalHash: Long,
    label: String,
  ): IO[Unit] =
    replayDir.fold(IO.unit): dir =>
      if replayLog.totalTicks <= 0L then IO.unit
      else
        val replayFile: ReplayFile =
          replayLog.toReplayFile(scenario.id, scenario.rulesHash, Some(finalHash))
        val targetPath: Path = dir.resolve(ReplayStorage.defaultFileName(scenario.id, label)).nn
        ReplayStorage
          .save[IO](targetPath, replayFile)
          .flatMap(saved => IO.println(s"Saved replay: $saved (${replayFile.commandCount} commands)"))
          .handleErrorWith(err => IO.consoleForIO.errorln(s"Failed to save replay: ${err.getMessage}"))
  end saveReplayIfEnabled

  private def runVerifyReplay(path: Path): IO[ExitCode] =
    for
      exists <- IO.blocking(Files.exists(path))
      code <-
        if !exists then
          IO.consoleForIO.errorln(s"Replay file not found: $path").as(ExitCode.Error)
        else
          ReplayStorage.load[IO](path).flatMap:
            case Left(err) =>
              IO.consoleForIO.errorln(s"Invalid replay file '$path': ${err.message}").as(ExitCode.Error)
            case Right(replay) =>
              for
                t0 <- IO.monotonic
                result <- IO.blocking(ReplayVerifier.verifyFile(replay))
                t1 <- IO.monotonic
                elapsedMs: Double = (t1 - t0).toNanos.toDouble / NanosPerMs
                exit <- reportVerification(path, result, elapsedMs)
              yield exit
    yield code
  end runVerifyReplay

  private def reportVerification(
    path: Path,
    result: ReplayVerificationResult,
    elapsedMs: Double,
  ): IO[ExitCode] =
    (result.tag: @switch) match
      case ReplayVerificationResult.VerifiedTag =>
        val v: ReplayVerificationResult.Verified = result.asInstanceOf[ReplayVerificationResult.Verified]
        IO.println(
          f"VERIFIED: $path | scenario=${v.scenarioId} | ticks=${v.totalTicks} | " +
            f"commands=${v.commandCount} | StateHash=${v.computedHash} | elapsed=$elapsedMs%.1f ms",
        ).as(ExitCode.Success)

      case ReplayVerificationResult.ReplayedWithoutExpectedHashTag =>
        val r: ReplayVerificationResult.ReplayedWithoutExpectedHash =
          result.asInstanceOf[ReplayVerificationResult.ReplayedWithoutExpectedHash]
        IO.println(
          f"REPLAYED (no expected hash): $path | scenario=${r.scenarioId} | ticks=${r.totalTicks} | " +
            f"commands=${r.commandCount} | computed StateHash=${r.computedHash} | elapsed=$elapsedMs%.1f ms",
        ).as(ExitCode.Success)

      case ReplayVerificationResult.RulesHashMismatchTag =>
        val m: ReplayVerificationResult.RulesHashMismatch =
          result.asInstanceOf[ReplayVerificationResult.RulesHashMismatch]
        IO.consoleForIO
          .errorln(
            s"FAILED (rules mismatch): $path | scenario=${m.scenarioId} | " +
              s"file rulesHash=${m.expectedRulesHash} != current rulesHash=${m.actualRulesHash}",
          )
          .as(ExitCode.Error)

      case ReplayVerificationResult.StateHashMismatchTag =>
        val m: ReplayVerificationResult.StateHashMismatch =
          result.asInstanceOf[ReplayVerificationResult.StateHashMismatch]
        IO.consoleForIO
          .errorln(
            s"FAILED (desync): $path | scenario=${m.scenarioId} | ticks=${m.totalTicks} | " +
              s"expected StateHash=${m.expectedHash} != computed StateHash=${m.computedHash}",
          )
          .as(ExitCode.Error)

      case ReplayVerificationResult.UnknownScenarioTag =>
        val u: ReplayVerificationResult.UnknownScenario =
          result.asInstanceOf[ReplayVerificationResult.UnknownScenario]
        IO.consoleForIO
          .errorln(s"FAILED (unknown scenario): $path | scenario='${u.scenarioId}'")
          .as(ExitCode.Error)

      case other =>
        IO.raiseError(IllegalStateException(s"Unhandled ReplayVerificationResult tag: $other"))
  end reportVerification

  private def runInspectReplay(path: Path): IO[ExitCode] =
    for
      exists <- IO.blocking(Files.exists(path))
      code <-
        if !exists then
          IO.consoleForIO.errorln(s"Replay file not found: $path").as(ExitCode.Error)
        else
          ReplayStorage.load[IO](path).flatMap:
            case Left(err) =>
              IO.consoleForIO.errorln(s"Invalid replay file '$path': ${err.message}").as(ExitCode.Error)
            case Right(replay) =>
              IO.print(ReplayFormatter.format(replay)).as(ExitCode.Success)
    yield code
  end runInspectReplay

end Main
