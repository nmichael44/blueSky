package bluesky.engine

import bluesky.core.model.{ GameRules, GameState }
import bluesky.core.sim.GameEvent
import cats.Parallel
import cats.effect.{ Async, Temporal }
import cats.syntax.applicative.*
import cats.syntax.flatMap.*
import cats.syntax.foldable.*
import cats.syntax.functor.*
import fs2.concurrent.{ SignallingRef, Topic }
import scala.concurrent.duration.{ Duration, DurationLong, FiniteDuration }

final class SimulationEngine[F[_]: { Temporal as temporal }] private (
  rules: GameRules,
  commandSource: CommandSource[F],
  stepper: SimulationStepper[F],
  val snapshots: SignallingRef[F, RenderFrame],
  val events: Topic[F, GameEvent],
  tickDuration: FiniteDuration,
  onStateAdvanced: GameState => F[Unit],
):
  import SimulationEngine.*

  val currentState: F[GameState] = snapshots.get.map(_.current)

  /** Advances the simulation by one logical tick, publishing the snapshot and domain events. */
  val stepOnce: F[GameState] =
    for
      frame <- snapshots.get
      prev: GameState = frame.current
      commands <- commandSource.commandsForTick(prev.tick)
      (next, emitted) <- stepper.step(prev, commands, rules)
      _ <- onStateAdvanced(next)
      now <- temporal.monotonic
      _ <- snapshots.set(RenderFrame(previous = prev, current = next, tickTimeNanos = now.toNanos))
      _ <- emitted.traverse_(events.publish1)
    yield next
  end stepOnce

  /** Advances one tick and sleeps any remaining time within the fixed tick budget. */
  private val stepPaced: F[GameState] =
    for
      start <- temporal.monotonic
      next <- stepOnce
      endTime <- temporal.monotonic
      elapsed: FiniteDuration = endTime - start
      remaining: FiniteDuration = tickDuration - elapsed
      _ <- temporal.sleep(remaining).whenA(remaining > Duration.Zero)
    yield next
  end stepPaced

  /** Runs exactly `count` fixed-timestep ticks and returns the resulting `GameState`. */
  def runTicks(count: Long): F[GameState] =
    def loop(remaining: Long): F[GameState] =
      if remaining <= ZeroTicks then currentState
      else stepPaced >> loop(remaining - OneTick)
    end loop

    loop(count)
  end runTicks

  /** Runs the fixed-timestep simulation loop continuously until cancelled. */
  val runForever: F[Nothing] = stepPaced.foreverM

end SimulationEngine

object SimulationEngine:
  inline val TicksPerSecond = 20
  private inline val MillisPerSecond = 1000L
  private inline val TickMillis = MillisPerSecond / TicksPerSecond
  private inline val ZeroTicks = 0L
  private inline val OneTick = 1L

  val DefaultTickDuration: FiniteDuration = TickMillis.millis

  def create[F[_]: { Temporal as temporal }](
    initialState: GameState,
    rules: GameRules,
    commandSource: CommandSource[F],
    tickDuration: FiniteDuration = DefaultTickDuration,
    stepper: Option[SimulationStepper[F]] = None,
    onStateAdvanced: Option[GameState => F[Unit]] = None,
  ): F[SimulationEngine[F]] =
    val resolvedStepper: SimulationStepper[F] = stepper.getOrElse(SequentialStepper[F]())
    val stateHook: GameState => F[Unit] = onStateAdvanced.getOrElse(_ => temporal.unit)
    for
      now <- temporal.monotonic
      initialFrame: RenderFrame = RenderFrame(
        previous = initialState,
        current = initialState,
        tickTimeNanos = now.toNanos,
      )
      snapshots <- SignallingRef.of[F, RenderFrame](initialFrame)
      events <- Topic[F, GameEvent]
    yield SimulationEngine(rules, commandSource, resolvedStepper, snapshots, events, tickDuration, stateHook)
  end create

  /** Creates a `SimulationEngine` configured with multi-core `ParallelStepper` execution. */
  def createParallel[F[_]: { Async, Parallel }](
    initialState: GameState,
    rules: GameRules,
    commandSource: CommandSource[F],
    tickDuration: FiniteDuration = DefaultTickDuration,
    shardSize: Int = ParallelStepper.DefaultShardSize,
    onStateAdvanced: Option[GameState => F[Unit]] = None,
  ): F[SimulationEngine[F]] =
    create(
      initialState = initialState,
      rules = rules,
      commandSource = commandSource,
      tickDuration = tickDuration,
      stepper = Some(ParallelStepper[F](shardSize)),
      onStateAdvanced = onStateAdvanced,
    )
  end createParallel

end SimulationEngine
