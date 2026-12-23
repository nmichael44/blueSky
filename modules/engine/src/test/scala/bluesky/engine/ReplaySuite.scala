package bluesky.engine

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.*
import bluesky.core.scenario.Skirmish80x56
import bluesky.core.sim.{ CommandPayload, PlayerCommand, StateHash }
import bluesky.core.world.StaticMap
import bluesky.protocol.ReplayFile
import cats.effect.{ IO, Resource }
import cats.syntax.foldable.*
import java.nio.file.{ Files, Path }
import java.time.Instant
import munit.CatsEffectSuite

final class ReplaySuite extends CatsEffectSuite:

  private inline val Seed = 777L
  private inline val TicksToRun = 40L
  private inline val MapSize = 24

  private val player1: PlayerId = PlayerId(1)
  private val player2: PlayerId = PlayerId(2)
  private val marineKind: UnitKindId = UnitKindId(1)

  private val rules: GameRules = GameRules.fromSpecs(
    specs = Seq(
      UnitSpec(
        kind = marineKind,
        name = "Marine",
        maxHp = Fixed.fromInt(45),
        moveSpeed = Fixed.fromInt(4),
        radius = Fixed.fromRatio(3L, 8L),
        supplyCost = 1,
        layer = MovementLayer.Ground,
        weapon = Some(WeaponSpec(damage = Fixed.fromInt(6), range = Fixed.fromInt(5), cooldownTicks = 12)),
      ),
    ),
    map = StaticMap.open(MapSize, MapSize),
  )

  private val initialMatch: GameState = GameState.initial(
    seed = Seed,
    players = Vector(
      PlayerState(player1, 100, 0, 0, 50, 0),
      PlayerState(player2, 100, 0, 0, 50, 0),
    ),
  )

  test("RecordingCommandSource captures live match commands and ReplayVerifier reproduces state bit-for-bit"):
    val program: IO[(GameState, ReplayLog)] =
      for
        queue <- LocalCommandQueue.create[IO]
        recorder <- RecordingCommandSource.wrap[IO](Seed, queue)
        engine <- SimulationEngine.createParallel[IO](initialMatch, rules, recorder)
        _ <- Vector(
          PlayerCommand(Tick.Zero, player1, CommandPayload.SpawnUnit(marineKind, Vec2.fromInts(4, 10))),
          PlayerCommand(Tick.Zero, player2, CommandPayload.SpawnUnit(marineKind, Vec2.fromInts(14, 10))),
        ).traverse_(queue.submit)
        _ <- engine.stepOnce
        _ <- queue.submit(
          PlayerCommand(
            Tick(1L),
            player1,
            CommandPayload.IssueOrder(Vector(EntityId(1)), UnitOrder.AttackMove(Vec2.fromInts(14, 10)), queued = false),
          ),
        )
        finalState <- (1L until TicksToRun).foldLeft(engine.currentState)((acc, _) => acc.flatMap(_ => engine.stepOnce))
        log <- recorder.snapshotLog
      yield (finalState, log)

    program.map: (finalState, log) =>
      assertEquals(log.totalTicks, TicksToRun)
      assertEquals(log.commandCount, 3)
      assert(ReplayVerifier.verify(initialMatch, rules, log, finalState))

  test("ReplayStorage persists .bsrep files and ReplayVerifier.verifyFile validates hash, rules, and scenario"):
    val tempDirRes: Resource[IO, Path] =
      Resource.make(IO.blocking(Files.createTempDirectory("bluesky-replay-test").nn)): dir =>
        Resource
          .fromAutoCloseable(IO.blocking(Files.list(dir).nn))
          .use(s => IO.blocking(s.forEach(p => Files.deleteIfExists(p)))) >>
          IO.blocking(Files.deleteIfExists(dir)).void

    val scenario = Skirmish80x56
    val startState: GameState = scenario.buildInitialState(Seed)

    tempDirRes.use: dir =>
      for
        queue <- LocalCommandQueue.create[IO]
        recorder <- RecordingCommandSource.wrap[IO](Seed, queue)
        engine <- SimulationEngine.createParallel[IO](startState, scenario.rules, recorder)
        _ <- queue.submit(
          PlayerCommand(
            Tick(1L),
            Skirmish80x56.Player1,
            CommandPayload.IssueOrder(Vector(EntityId(28)), UnitOrder.HoldPosition, queued = false),
          ),
        )
        finalState <- (0L until 15L).foldLeft(engine.currentState)((acc, _) => acc.flatMap(_ => engine.stepOnce))
        log <- recorder.snapshotLog
        expectedHash: Long = StateHash.compute(finalState)
        replayFile: ReplayFile = log.toReplayFile(scenario.id, scenario.rulesHash, Some(expectedHash))
        fileName: String = ReplayStorage.defaultFileName(scenario.id, "Alice / Test!", Instant.EPOCH)
        _ = assertEquals(fileName, "19700101-000000-skirmish-80x56-Alice___Test_.bsrep")
        savedPath <- ReplayStorage.save[IO](dir.resolve(fileName).nn, replayFile)
        loadedEither <- ReplayStorage.load[IO](savedPath)
      yield
        assertEquals(loadedEither, Right(replayFile))
        val loaded: ReplayFile = loadedEither.toOption.get

        // Valid replay verifies bit-identically
        assertEquals(
          ReplayVerifier.verifyFile(loaded),
          ReplayVerificationResult.Verified(scenario.id, log.totalTicks, log.commandCount, expectedHash),
        )

        // Server-style replay without expected hash replays cleanly
        assertEquals(
          ReplayVerifier.verifyFile(loaded.copy(finalStateHash = None)),
          ReplayVerificationResult.ReplayedWithoutExpectedHash(
            scenario.id,
            log.totalTicks,
            log.commandCount,
            expectedHash,
          ),
        )

        // Corrupted state hash is caught
        assertEquals(
          ReplayVerifier.verifyFile(loaded.copy(finalStateHash = Some(expectedHash ^ 1L))),
          ReplayVerificationResult.StateHashMismatch(scenario.id, log.totalTicks, expectedHash ^ 1L, expectedHash),
        )

        // Rules hash mismatch is caught before running simulation
        assertEquals(
          ReplayVerifier.verifyFile(loaded.copy(rulesHash = scenario.rulesHash ^ 1L)),
          ReplayVerificationResult.RulesHashMismatch(scenario.id, scenario.rulesHash ^ 1L, scenario.rulesHash),
        )

        // Unknown scenario is reported cleanly
        assertEquals(
          ReplayVerifier.verifyFile(loaded.copy(scenarioId = "no-such-map")),
          ReplayVerificationResult.UnknownScenario("no-such-map"),
        )

  test("ReplayFormatter renders readable header and chronological commands for .bsrep inspection"):
    val sample: ReplayFile = ReplayFile(
      formatVersion = 1,
      scenarioId = Skirmish80x56.id,
      seed = 42L,
      rulesHash = 98765L,
      totalTicks = 40L,
      finalStateHash = Some(123456L),
      commandsByTick = Map(
        Tick(10L) -> Vector(
          PlayerCommand(
            Tick(10L),
            player2,
            CommandPayload.IssueOrder(
              Vector(EntityId(5)),
              UnitOrder.Patrol(Vec2.fromInts(12, 8), Some(Vec2.fromInts(4, 8))),
              queued = true,
            ),
          ),
        ),
        Tick(2L) -> Vector(
          PlayerCommand(Tick(2L), player1, CommandPayload.TrainUnit(EntityId(1), marineKind)),
        ),
        Tick(12L) -> Vector(
          PlayerCommand(Tick(12L), player1, CommandPayload.ReturnCargo(Vector(EntityId(3), EntityId(4)))),
        ),
      ),
    )

    val text: String = ReplayFormatter.format(sample)
    assert(text.contains("Scenario:        skirmish-80x56"))
    assert(text.contains("TotalTicks:      40 (2.0s @ 20 Hz)"))
    assert(text.contains("FinalStateHash:  123456"))
    assert(text.contains("NonEmptyTurns:   3 (3 commands)"))
    assert(text.contains("t=00012  P1  ReturnCargo(entities=[3, 4])"))
    val idxEarly: Int = text.indexOf("t=00002  P1  TrainUnit(building=1, unitKind=1)")
    val idxLate: Int = text.indexOf(
      "t=00010  P2  IssueOrder(entities=[5], order=Patrol(target=(12.00, 8.00), return=(4.00, 8.00)), queued=true)",
    )
    assert(idxEarly >= 0 && idxLate > idxEarly)

end ReplaySuite
