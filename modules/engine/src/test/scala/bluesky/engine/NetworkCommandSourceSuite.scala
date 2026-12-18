package bluesky.engine

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.*
import bluesky.core.sim.{ CommandPayload, PlayerCommand, Simulation, StateHash }
import bluesky.core.world.StaticMap
import bluesky.server.{ RelayServer, RelayServerConfig, RelaySettings }
import cats.effect.IO
import cats.syntax.parallel.*
import com.comcast.ip4s.{ host, port }
import munit.CatsEffectSuite
import scala.concurrent.duration.DurationInt

final class NetworkCommandSourceSuite extends CatsEffectSuite:
  private inline val ScenarioId = "skirmish-16x16"
  private inline val MapSize = 16
  private inline val TwoPlayers = 2
  private inline val InputDelay = 3
  private inline val HashInterval = 10
  private inline val FastHashInterval = 5
  private inline val MatchTicks = 50L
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
        PlayerState(player1, p1Minerals, InitialGas, ZeroSupply, SupplyCap),
        PlayerState(player2, InitialMinerals, InitialGas, ZeroSupply, SupplyCap),
      ),
    )
  end initialState

  private def serverConfig(hashInterval: Int): RelayServerConfig =
    RelayServerConfig(
      host = host"127.0.0.1",
      port = port"0",
      settings = RelaySettings(inputDelayTicks = InputDelay, hashIntervalTicks = hashInterval),
    )
  end serverConfig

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

        runP1 = for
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

        runP2 = for
          _ <- eng2.runTicks(10L)
          _ <- net2.submit(
            PlayerCommand(
              Tick.Zero,
              player2,
              CommandPayload.IssueOrder(Vector(EntityId(2)), UnitOrder.AttackMove(Vec2.fromInts(3, 8)), queued = false),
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
        _ = assertEquals(status1.tag, NetworkStatus.TagDesynced)
        _ = assertEquals(status2.tag, NetworkStatus.TagDesynced)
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
          _ = assertEquals(st.tag, NetworkStatus.TagDisconnected)
        yield ()

end NetworkCommandSourceSuite
