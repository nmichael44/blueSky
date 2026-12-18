package bluesky.engine

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.*
import bluesky.core.sim.{ CommandPayload, PlayerCommand }
import bluesky.core.world.StaticMap
import cats.effect.IO
import cats.syntax.foldable.*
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
      PlayerState(player1, 100, 0, 0, 50),
      PlayerState(player2, 100, 0, 0, 50),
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

end ReplaySuite
