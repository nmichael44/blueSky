package bluesky.engine

import bluesky.core.model.Tick
import bluesky.core.sim.PlayerCommand
import cats.Applicative
import cats.effect.Concurrent
import cats.effect.std.Queue
import cats.syntax.functor.*

/** Lockstep-ready command intake abstraction.
  *
  * Local queues, replay files, and future network lockstep peers all implement this same interface.
  */
trait CommandSource[F[_]]:
  def commandsForTick(tick: Tick): F[Vector[PlayerCommand]]
end CommandSource

final class LocalCommandQueue[F[_]: { Concurrent }] private (
  queue: Queue[F, PlayerCommand],
) extends CommandSource[F]:

  def submit(command: PlayerCommand): F[Unit] = queue.offer(command)

  override def commandsForTick(tick: Tick): F[Vector[PlayerCommand]] =
    queue.tryTakeN(None).map(drained => drained.iterator.map(_.copy(tick = tick)).toVector)
  end commandsForTick

end LocalCommandQueue

object LocalCommandQueue:
  def create[F[_]: { Concurrent }]: F[LocalCommandQueue[F]] =
    Queue.unbounded[F, PlayerCommand].map(LocalCommandQueue(_))
  end create
end LocalCommandQueue

final class ScriptedCommandSource[F[_]: { Applicative as applicative }](
  commandsByTick: Map[Tick, Vector[PlayerCommand]],
) extends CommandSource[F]:

  override def commandsForTick(tick: Tick): F[Vector[PlayerCommand]] =
    applicative.pure(commandsByTick.getOrElse(tick, Vector.empty))
  end commandsForTick

end ScriptedCommandSource
