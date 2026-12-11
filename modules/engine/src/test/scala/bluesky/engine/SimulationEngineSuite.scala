package bluesky.engine

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.*
import bluesky.core.sim.*
import cats.effect.IO
import cats.effect.testkit.TestControl
import munit.CatsEffectSuite
import scala.concurrent.duration.DurationLong

final class SimulationEngineSuite extends CatsEffectSuite:

  private inline val DefaultSeed = 99L
  private inline val TicksToRun = 100L
  private inline val ExpectedElapsedMillis = 5000L
  private inline val EventBufferSize = 64
  private inline val RiflemanHp = 45

  private val player1: PlayerId = PlayerId(1)
  private val riflemanKind: UnitKindId = UnitKindId(1)

  private val rules: GameRules = GameRules.fromSpecs(
    Seq(
      UnitSpec(
        kind = riflemanKind,
        name = "Rifleman",
        maxHp = Fixed.fromInt(RiflemanHp),
        moveSpeed = Fixed.fromInt(3),
        radius = Fixed.fromRatio(3L, 8L),
        supplyCost = 1,
        layer = MovementLayer.Ground,
      ),
    ),
  )

  private def initialMatch: GameState =
    GameState.initial(
      seed = DefaultSeed,
      players = Vector(PlayerState(player1, 50, 0, 0, 10)),
    )
  end initialMatch

  test("fixed-timestep 20 Hz loop advances 100 ticks in virtual time and publishes snapshots"):
    val program: IO[(RenderFrame, Long)] =
      for
        start <- IO.monotonic
        source = ScriptedCommandSource[IO](Map.empty)
        engine <- SimulationEngine.create[IO](initialMatch, rules, source)
        _ <- engine.runTicks(TicksToRun)
        endTime <- IO.monotonic
        frame <- engine.snapshots.get
      yield (frame, (endTime - start).toMillis)

    TestControl.executeEmbed(program).map: (frame, elapsedMs) =>
      assertEquals(frame.previous.tick, Tick(TicksToRun - 1L))
      assertEquals(frame.current.tick, Tick(TicksToRun))
      assertEquals(elapsedMs, ExpectedElapsedMillis)

  test("LocalCommandQueue delivers submitted commands and broadcasts GameEvents on Topic"):
    val spawnPos: Vec2 = Vec2.fromInts(7, 8)
    val program: IO[(GameState, Vector[GameEvent])] =
      for
        queue <- LocalCommandQueue.create[IO]
        engine <- SimulationEngine.create[IO](initialMatch, rules, queue)
        result <- engine.events.subscribeAwait(EventBufferSize).use: stream =>
          for
            collectorFiber <- stream.take(1).compile.toVector.start
            _ <- queue.submit(PlayerCommand(Tick.Zero, player1, CommandPayload.SpawnUnit(riflemanKind, spawnPos)))
            finalState <- engine.stepOnce
            collected <- collectorFiber.joinWithNever
          yield (finalState, collected)
      yield result

    program.map: (finalState, collected) =>
      assertEquals(finalState.entityCount, 1)
      assertEquals(collected, Vector(GameEvent.EntitySpawned(EntityId.First, riflemanKind, player1, spawnPos)))

  test("SimulationEngine with ScriptedCommandSource matches pure Simulation.runScript bit-for-bit"):
    val script: Map[Tick, Vector[PlayerCommand]] = Map(
      Tick(0L) -> Vector(
        PlayerCommand(Tick(0L), player1, CommandPayload.SpawnUnit(riflemanKind, Vec2.fromInts(1, 2))),
      ),
      Tick(5L) -> Vector(
        PlayerCommand(
          Tick(5L),
          player1,
          CommandPayload.IssueOrder(Vector(EntityId.First), UnitOrder.MoveTo(Vec2.fromInts(10, 10)), queued = false),
        ),
      ),
      Tick(12L) -> Vector(
        PlayerCommand(Tick(12L), player1, CommandPayload.DebugDealDamage(EntityId.First, Fixed.fromInt(20))),
      ),
    )

    val (expectedState, _) = Simulation.runScript(initialMatch, rules, script, TicksToRun)

    val engineProgram: IO[GameState] =
      for
        source = ScriptedCommandSource[IO](script)
        engine <- SimulationEngine.create[IO](initialMatch, rules, source)
        result <- engine.runTicks(TicksToRun)
      yield result

    TestControl.executeEmbed(engineProgram).map: actualState =>
      assertEquals(actualState, expectedState)

end SimulationEngineSuite
