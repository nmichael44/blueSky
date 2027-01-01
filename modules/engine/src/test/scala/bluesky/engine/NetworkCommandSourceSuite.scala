package bluesky.engine

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.*
import bluesky.core.scenario.Skirmish80x56
import bluesky.core.sim.{ CommandPayload, PlayerCommand, Simulation, StateHash }
import bluesky.core.world.StaticMap
import bluesky.protocol.{ ReplayCodec, ReplayFile }
import bluesky.server.{ RelayServer, RelayServerConfig, RelaySettings }
import cats.effect.{ IO, Resource }
import cats.syntax.foldable.*
import cats.syntax.parallel.*
import com.comcast.ip4s.{ host, port }
import java.nio.file.{ Files, Path }
import java.util.Arrays
import munit.CatsEffectSuite
import scala.concurrent.duration.DurationInt
import scala.jdk.CollectionConverters.*

final class NetworkCommandSourceSuite extends CatsEffectSuite:
  private inline val ScenarioId = "skirmish-16x16"
  private inline val MapSize = 16
  private inline val TwoPlayers = 2
  private inline val InputDelay = 3
  private inline val HashInterval = 10
  private inline val FastHashInterval = 5
  private inline val MatchTicks = 50L
  private inline val SkirmishMatchTicks = 30L
  private inline val MidMatchSplitTicks = 10L
  private inline val ReplayPollAttempts = 40
  private inline val ReplayPollIntervalMillis = 25
  private inline val ExpectedSubmittedCommands = 4
  private inline val InitialMinerals = 100
  private inline val InitialGas = 50
  private inline val SupplyCap = 20
  private inline val ZeroSupply = 0
  private inline val MarineHp = 45
  private inline val MarineDamage = 6
  private inline val MarineRange = 5
  private inline val MarineCooldown = 10

  private val player1: PlayerId = PlayerId(1)
  private val player2: PlayerId = PlayerId(2)
  private val marineKind: UnitKindId = UnitKindId(1)

  private val marineSpec: UnitSpec = UnitSpec(
    kind = marineKind,
    name = "Marine",
    maxHp = Fixed.fromInt(MarineHp),
    moveSpeed = Fixed.fromRatio(3, 10),
    radius = Fixed.Half,
    supplyCost = 1,
    layer = MovementLayer.Ground,
    weapon = Some(WeaponSpec(Fixed.fromInt(MarineDamage), Fixed.fromInt(MarineRange), MarineCooldown)),
  )

  private val rules: GameRules =
    GameRules.fromSpecs(Seq(marineSpec), StaticMap.open(MapSize, MapSize))

  private val rulesHash: Long = StateHash.rulesHash(rules)

  private def initialState(seed: Long, p1Minerals: Int = InitialMinerals): GameState =
    GameState.initial(
      seed = seed,
      players = Vector(
        PlayerState(player1, p1Minerals, InitialGas, ZeroSupply, SupplyCap, 0),
        PlayerState(player2, InitialMinerals, InitialGas, ZeroSupply, SupplyCap, 0),
      ),
    )
  end initialState

  private def serverConfig(hashInterval: Int, replayDir: Option[Path] = None): RelayServerConfig =
    RelayServerConfig(
      host = host"127.0.0.1",
      port = port"0",
      settings = RelaySettings(inputDelayTicks = InputDelay, hashIntervalTicks = hashInterval),
      replayDir = replayDir,
    )
  end serverConfig

  private def listFiles(dir: Path): IO[List[Path]] =
    IO.blocking(Files.exists(dir)).flatMap: exists =>
      if !exists then IO.pure(Nil)
      else
        Resource
          .fromAutoCloseable(IO.blocking(Files.list(dir).nn))
          .use(stream => IO.blocking(stream.iterator().nn.asScala.toList))
  end listFiles

  private def deleteTree(path: Path): IO[Unit] =
    IO.blocking(Files.isDirectory(path)).flatMap: isDir =>
      if isDir then
        listFiles(path).flatMap(_.traverse_(deleteTree)) >> IO.blocking(Files.deleteIfExists(path)).void
      else IO.blocking(Files.deleteIfExists(path)).void
  end deleteTree

  private def waitForReplayFiles(dir: Path, attemptsLeft: Int): IO[List[Path]] =
    listFiles(dir).flatMap: found =>
      if found.nonEmpty || attemptsLeft <= 0 then IO.pure(found)
      else IO.sleep(ReplayPollIntervalMillis.millis) >> waitForReplayFiles(dir, attemptsLeft - 1)
  end waitForReplayFiles

  test("two independent SimulationEngines over RelayServer stay 100% bit-identical and match server replay"):
    val resources =
      for
        bound <- RelayServer.resource[IO](serverConfig(HashInterval))
        c1 <- RelayClient.connect[IO](bound.address, "Alice", rulesHash)
        c2 <- RelayClient.connect[IO](bound.address, "Bob", rulesHash)
      yield (bound, c1, c2)

    resources.use: (bound, c1, c2) =>
      for
        roomCode <- c1.createRoom(ScenarioId, TwoPlayers)
        _ <- c2.joinRoom(roomCode)
        _ <- c1.setReady(true)
        _ <- c2.setReady(true)
        (net1, net2) <- (c1.awaitMatchStart, c2.awaitMatchStart).parTupled

        _ = assertEquals(net1.session.seed, net2.session.seed)
        _ = assertEquals(net1.session.localPlayerId, player1)
        _ = assertEquals(net2.session.localPlayerId, player2)

        seed = net1.session.seed
        initState = initialState(seed)

        eng1 <- SimulationEngine.createParallel[IO](
          initialState = initState,
          rules = rules,
          commandSource = net1,
          tickDuration = 1.millis,
          onStateAdvanced = Some(net1.onStateAdvanced),
        )
        eng2 <- SimulationEngine.createParallel[IO](
          initialState = initState,
          rules = rules,
          commandSource = net2,
          tickDuration = 1.millis,
          onStateAdvanced = Some(net2.onStateAdvanced),
        )

        // Queue initial spawns and attack-move orders from both clients
        _ <- net1.submit(PlayerCommand(Tick.Zero, player1, CommandPayload.SpawnUnit(marineKind, Vec2.fromInts(3, 8))))
        _ <- net2.submit(PlayerCommand(Tick.Zero, player2, CommandPayload.SpawnUnit(marineKind, Vec2.fromInts(11, 8))))

        runP1 =
          for
            _ <- eng1.runTicks(10L)
            _ <- net1.submit(
              PlayerCommand(
                Tick.Zero,
                player1,
                CommandPayload.IssueOrder(
                  Vector(EntityId(1)),
                  UnitOrder.AttackMove(Vec2.fromInts(11, 8)),
                  queued = false,
                ),
              ),
            )
            final1 <- eng1.runTicks(MatchTicks - 10L)
          yield final1

        runP2 =
          for
            _ <- eng2.runTicks(10L)
            _ <- net2.submit(
              PlayerCommand(
                Tick.Zero,
                player2,
                CommandPayload.IssueOrder(
                  Vector(EntityId(2)),
                  UnitOrder.AttackMove(Vec2.fromInts(3, 8)),
                  queued = false
                ),
              ),
            )
            final2 <- eng2.runTicks(MatchTicks - 10L)
          yield final2

        (final1, final2) <- (runP1, runP2).parTupled
        status1 <- net1.status.get
        status2 <- net2.status.get
        recordedOpt <- bound.manager.recordedMatch(roomCode)

        _ = assertEquals(final1, final2)
        _ = assertEquals(StateHash.compute(final1), StateHash.compute(final2))
        _ = assertEquals(status1, NetworkStatus.Running)
        _ = assertEquals(status2, NetworkStatus.Running)
        _ = assert(final1.tick == Tick(MatchTicks))

        // Verify server-recorded turns replay to the exact same final state
        recorded = recordedOpt.get
        (replayed, _) = Simulation.runScript(initState, rules, recorded.commandsByTick, MatchTicks)
        _ = assertEquals(replayed, final1)
      yield ()

  test("periodic StateHash detects divergent client states and terminates both engines cleanly"):
    val resources =
      for
        bound <- RelayServer.resource[IO](serverConfig(FastHashInterval))
        c1 <- RelayClient.connect[IO](bound.address, "Alice", rulesHash)
        c2 <- RelayClient.connect[IO](bound.address, "Bob", rulesHash)
      yield (c1, c2)

    resources.use: (c1, c2) =>
      for
        roomCode <- c1.createRoom(ScenarioId, TwoPlayers)
        _ <- c2.joinRoom(roomCode)
        _ <- c1.setReady(true)
        _ <- c2.setReady(true)
        (net1, net2) <- (c1.awaitMatchStart, c2.awaitMatchStart).parTupled

        seed = net1.session.seed
        eng1 <- SimulationEngine.create[IO](
          initialState = initialState(seed, p1Minerals = InitialMinerals),
          rules = rules,
          commandSource = net1,
          tickDuration = 1.millis,
          onStateAdvanced = Some(net1.onStateAdvanced),
        )
        // Client 2 starts with a tampered mineral count -> triggers DesyncDetected at first hash tick
        eng2 <- SimulationEngine.create[IO](
          initialState = initialState(seed, p1Minerals = InitialMinerals + 1),
          rules = rules,
          commandSource = net2,
          tickDuration = 1.millis,
          onStateAdvanced = Some(net2.onStateAdvanced),
        )

        (res1, res2) <- (eng1.runTicks(20L).attempt, eng2.runTicks(20L).attempt).parTupled
        _ = assert(res1.isLeft)
        _ = assert(res2.isLeft)
        status1 <- net1.status.get
        status2 <- net2.status.get
        _ = assertEquals(status1.tag, NetworkStatus.DesyncedTag)
        _ = assertEquals(status2.tag, NetworkStatus.DesyncedTag)
      yield ()

  test("mid-match peer disconnect unblocks waiting SimulationEngine with NetworkMatchTerminated"):
    RelayServer.resource[IO](serverConfig(HashInterval)).use: bound =>
      RelayClient.connect[IO](bound.address, "Alice", rulesHash).use: c1 =>
        for
          roomCode <- c1.createRoom(ScenarioId, TwoPlayers)
          // Bob connects, starts the match, runs 2 ticks, then disconnects
          net1 <- RelayClient.connect[IO](bound.address, "Bob", rulesHash).use: c2 =>
            for
              _ <- c2.joinRoom(roomCode)
              _ <- c1.setReady(true)
              _ <- c2.setReady(true)
              (n1, _) <- (c1.awaitMatchStart, c2.awaitMatchStart).parTupled
            yield n1
          // Bob's socket is now closed; Alice trying to advance past pre-seeded ticks must terminate cleanly
          eng1 <- SimulationEngine.create[IO](
            initialState = initialState(net1.session.seed),
            rules = rules,
            commandSource = net1,
            tickDuration = 1.millis,
          )
          res <- eng1.runTicks(10L).attempt
          _ = assert(res.isLeft)
          st <- net1.status.get
          _ = assertEquals(st.tag, NetworkStatus.DisconnectedTag)
        yield ()

  test("live Skirmish80x56 match produces byte-identical P1/P2 .bsrep files and matching server .bsrep"):
    val tempRootRes: Resource[IO, Path] =
      Resource.make(IO.blocking(Files.createTempDirectory("bluesky-three-replay-test").nn))(deleteTree)

    tempRootRes.use: rootDir =>
      val serverDir: Path = rootDir.resolve("server").nn
      val p1Path: Path = rootDir.resolve("p1.bsrep").nn
      val p2Path: Path = rootDir.resolve("p2.bsrep").nn
      val skirmishRulesHash: Long = Skirmish80x56.rulesHash

      RelayServer.resource[IO](serverConfig(HashInterval, replayDir = Some(serverDir))).use: bound =>
        val clientsRes: Resource[IO, (RelayLobbyConnection[IO], RelayLobbyConnection[IO])] =
          for
            c1 <- RelayClient.connect[IO](bound.address, "Alice", skirmishRulesHash)
            c2 <- RelayClient.connect[IO](bound.address, "Bob", skirmishRulesHash)
          yield (c1, c2)

        for
          (final1, final2, hash1, hash2) <- clientsRes.use: (c1, c2) =>
            for
              roomCode <- c1.createRoom(Skirmish80x56.id, TwoPlayers)
              _ <- c2.joinRoom(roomCode)
              _ <- c1.setReady(true)
              _ <- c2.setReady(true)
              (net1, net2) <- (c1.awaitMatchStart, c2.awaitMatchStart).parTupled

              seed = net1.session.seed
              initState = Skirmish80x56.buildInitialState(seed)
              p1WorkerId = EntityId(
                initState.entities.iterator
                  .find((_, base) => base.owner == player1 && base.spec.isWorker)
                  .get
                  ._1,
              )
              p2WorkerId = EntityId(
                initState.entities.iterator
                  .find((_, base) => base.owner == player2 && base.spec.isWorker)
                  .get
                  ._1,
              )
              p1ArmyId = EntityId(
                initState.entities.iterator
                  .find((_, base) => base.owner == player1 && !base.spec.isBuilding && !base.spec.isWorker)
                  .get
                  ._1,
              )
              p2ArmyId = EntityId(
                initState.entities.iterator
                  .find((_, base) => base.owner == player2 && !base.spec.isBuilding && !base.spec.isWorker)
                  .get
                  ._1,
              )
              p1MineralId = EntityId(
                initState.resources.iterator
                  .find((_, node) => node.kind == ResourceKind.Minerals)
                  .get
                  ._1,
              )

              rec1 <- RecordingCommandSource.wrap[IO](seed, net1)
              rec2 <- RecordingCommandSource.wrap[IO](seed, net2)

              eng1 <- SimulationEngine.createParallel[IO](
                initialState = initState,
                rules = Skirmish80x56.rules,
                commandSource = rec1,
                tickDuration = 1.millis,
                onStateAdvanced = Some(net1.onStateAdvanced),
              )
              eng2 <- SimulationEngine.createParallel[IO](
                initialState = initState,
                rules = Skirmish80x56.rules,
                commandSource = rec2,
                tickDuration = 1.millis,
                onStateAdvanced = Some(net2.onStateAdvanced),
              )

              // Opening orders from both players
              _ <- net1.submit(
                PlayerCommand(
                  Tick.Zero,
                  player1,
                  CommandPayload.IssueOrder(Vector(p1WorkerId), UnitOrder.Gather(p1MineralId), queued = false),
                ),
              )
              _ <- net2.submit(
                PlayerCommand(
                  Tick.Zero,
                  player2,
                  CommandPayload.IssueOrder(Vector(p2ArmyId), UnitOrder.Patrol(Vec2.fromInts(40, 28)), queued = false),
                ),
              )

              runP1 =
                for
                  _ <- eng1.runTicks(MidMatchSplitTicks)
                  _ <- net1.submit(
                    PlayerCommand(
                      Tick.Zero,
                      player1,
                      CommandPayload.IssueOrder(
                        Vector(p1ArmyId),
                        UnitOrder.AttackMove(Vec2.fromInts(40, 28)),
                        queued = false,
                      ),
                    ),
                  )
                  endState <- eng1.runTicks(SkirmishMatchTicks - MidMatchSplitTicks)
                yield endState

              runP2 =
                for
                  _ <- eng2.runTicks(MidMatchSplitTicks)
                  _ <- net2.submit(
                    PlayerCommand(
                      Tick.Zero,
                      player2,
                      CommandPayload.IssueOrder(Vector(p2WorkerId), UnitOrder.HoldPosition, queued = false),
                    ),
                  )
                  endState <- eng2.runTicks(SkirmishMatchTicks - MidMatchSplitTicks)
                yield endState

              (st1, st2) <- (runP1, runP2).parTupled
              log1 <- rec1.snapshotLog
              log2 <- rec2.snapshotLog
              h1 = StateHash.compute(st1)
              h2 = StateHash.compute(st2)
              _ <- ReplayStorage.save[IO](p1Path, log1.toReplayFile(Skirmish80x56.id, skirmishRulesHash, Some(h1)))
              _ <- ReplayStorage.save[IO](p2Path, log2.toReplayFile(Skirmish80x56.id, skirmishRulesHash, Some(h2)))
            yield (st1, st2, h1, h2)

          // Both client sockets are now closed -> RelayServer archives and writes the server .bsrep file
          serverFiles <- waitForReplayFiles(serverDir, ReplayPollAttempts)
          _ = assertEquals(serverFiles.size, 1)
          serverPath = serverFiles.head
          _ = assert(serverPath.getFileName.toString.endsWith(ReplayCodec.FileExtension))

          p1Bytes <- IO.blocking(Files.readAllBytes(p1Path).nn)
          p2Bytes <- IO.blocking(Files.readAllBytes(p2Path).nn)
          serverBytes <- IO.blocking(Files.readAllBytes(serverPath).nn)

          // 1. Player 1 and Player 2 .bsrep binary files are 100% byte-for-byte identical
          _ = assertEquals(final1, final2)
          _ = assertEquals(hash1, hash2)
          _ = assert(Arrays.equals(p1Bytes, p2Bytes))

          // 2. All three files decode cleanly and share identical seed, rulesHash, and commandsByTick
          p1Decoded <- ReplayStorage.load[IO](p1Path)
          p2Decoded <- ReplayStorage.load[IO](p2Path)
          serverDecoded <- ReplayStorage.load[IO](serverPath)
          p1Replay = p1Decoded.toOption.get
          p2Replay = p2Decoded.toOption.get
          serverReplay = serverDecoded.toOption.get

          _ = assertEquals(p1Replay, p2Replay)
          _ = assertEquals(p1Replay.commandCount, ExpectedSubmittedCommands)
          _ = assertEquals(serverReplay.scenarioId, p1Replay.scenarioId)
          _ = assertEquals(serverReplay.seed, p1Replay.seed)
          _ = assertEquals(serverReplay.rulesHash, p1Replay.rulesHash)
          _ = assertEquals(serverReplay.commandsByTick, p1Replay.commandsByTick)
          _ = assertEquals(serverReplay.finalStateHash, None)
          _ = assert(serverBytes.nonEmpty)

          // Server replay differs only in totalTicks and finalStateHash (None); normalizing both yields exact P1 bytes
          normalizedServer: ReplayFile =
            serverReplay.copy(totalTicks = p1Replay.totalTicks, finalStateHash = p1Replay.finalStateHash)
          _ = assert(Arrays.equals(ReplayCodec.encode(normalizedServer), p1Bytes))

          // 3. Headless ReplayVerifier validates all three files
          _ = assertEquals(
            ReplayVerifier.verifyFile(p1Replay),
            ReplayVerificationResult.Verified(Skirmish80x56.id, SkirmishMatchTicks, ExpectedSubmittedCommands, hash1),
          )
          _ = assertEquals(
            ReplayVerifier.verifyFile(p2Replay),
            ReplayVerificationResult.Verified(Skirmish80x56.id, SkirmishMatchTicks, ExpectedSubmittedCommands, hash2),
          )
          serverVerif = ReplayVerifier.verifyFile(serverReplay)
          _ = assertEquals(serverVerif.tag, ReplayVerificationResult.ReplayedWithoutExpectedHashTag)
          _ = assert(serverVerif.isSuccess)
          _ = assertEquals(
            serverVerif.asInstanceOf[ReplayVerificationResult.ReplayedWithoutExpectedHash].commandCount,
            ExpectedSubmittedCommands,
          )
        yield ()

end NetworkCommandSourceSuite
