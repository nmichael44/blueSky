package bluesky.engine

import bluesky.core.model.{ GameRules, GameState, Tick }
import bluesky.core.sim.{ PlayerCommand, Simulation }
import cats.Applicative
import cats.effect.{ Ref, Sync }
import cats.syntax.flatMap.*
import cats.syntax.functor.*

/** Compact, deterministic match replay storing only the initial seed, tick count, and non-empty command ticks. */
final case class ReplayLog(
  seed: Long,
  totalTicks: Long,
  commandsByTick: Map[Tick, Vector[PlayerCommand]],
) derives CanEqual:
  private inline val OneTick = 1L

  def commandCount: Int = commandsByTick.valuesIterator.map(_.size).sum

  def record(tick: Tick, commands: Vector[PlayerCommand]): ReplayLog =
    val updatedMap: Map[Tick, Vector[PlayerCommand]] =
      if commands.isEmpty then commandsByTick
      else commandsByTick.updated(tick, commands)
    copy(totalTicks = math.max(totalTicks, tick.value + OneTick), commandsByTick = updatedMap)
  end record

  def toCommandSource[F[_]: { Applicative }]: ScriptedCommandSource[F] =
    ScriptedCommandSource[F](commandsByTick)
  end toCommandSource

end ReplayLog

object ReplayLog:
  private inline val ZeroTicks = 0L

  def empty(seed: Long): ReplayLog = ReplayLog(seed = seed, totalTicks = ZeroTicks, commandsByTick = Map.empty)
end ReplayLog

/** Decorator around any `CommandSource[F]` that records every executed tick's commands into a `ReplayLog`. */
final class RecordingCommandSource[F[_]: { Sync }] private (
  underlying: CommandSource[F],
  logRef: Ref[F, ReplayLog],
) extends CommandSource[F]:

  val snapshotLog: F[ReplayLog] = logRef.get

  override def commandsForTick(tick: Tick): F[Vector[PlayerCommand]] =
    for
      commands <- underlying.commandsForTick(tick)
      _ <- logRef.update(_.record(tick, commands))
    yield commands
  end commandsForTick

end RecordingCommandSource

object RecordingCommandSource:
  def wrap[F[_]: { Sync }](seed: Long, underlying: CommandSource[F]): F[RecordingCommandSource[F]] =
    Ref.of[F, ReplayLog](ReplayLog.empty(seed)).map(RecordingCommandSource(underlying, _))
  end wrap
end RecordingCommandSource

/** Verifies that replaying a `ReplayLog` through pure `Simulation.runScript` reproduces `expectedFinalState` bit-for-bit. */
object ReplayVerifier:

  def replay(initialState: GameState, rules: GameRules, log: ReplayLog): GameState =
    val (replayedState, _) = Simulation.runScript(initialState, rules, log.commandsByTick, log.totalTicks)
    replayedState
  end replay

  def verify(
    initialState: GameState,
    rules: GameRules,
    log: ReplayLog,
    expectedFinalState: GameState,
  ): Boolean =
    replay(initialState, rules, log) == expectedFinalState
  end verify

end ReplayVerifier
