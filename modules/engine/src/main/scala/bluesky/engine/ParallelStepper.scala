package bluesky.engine

import bluesky.core.model.{ GameRules, GameState, TileCoord }
import bluesky.core.sim.*
import bluesky.core.world.FlowField
import cats.{ Applicative, Parallel }
import cats.effect.Sync
import cats.syntax.flatMap.*
import cats.syntax.functor.*
import cats.syntax.parallel.*

/** Strategy for executing one logical simulation tick (sequential or multi-core parallel). */
trait SimulationStepper[F[_]]:
  def step(
    state: GameState,
    commands: Vector[PlayerCommand],
    rules: GameRules,
  ): F[(GameState, Vector[GameEvent])]
end SimulationStepper

final class SequentialStepper[F[_]: { Applicative as applicative }] extends SimulationStepper[F]:

  override def step(
    state: GameState,
    commands: Vector[PlayerCommand],
    rules: GameRules,
  ): F[(GameState, Vector[GameEvent])] =
    applicative.pure(Simulation.step(state, commands, rules))
  end step

end SequentialStepper

/** Multi-core deterministic fork-join stepper powered by Cats Effect 3 `Parallel[F]` (`parTraverse`).
  *
  * Fans out flow-field generation and entity movement/steering shards across CPU cores over the
  * frozen immutable `GameState`, then merges results in strict deterministic order before applying
  * `Reducer` — producing bit-identical state to `SequentialStepper`.
  */
final class ParallelStepper[F[_]: { Sync as sync, Parallel }](
  shardSize: Int = ParallelStepper.DefaultShardSize,
) extends SimulationStepper[F]:
  import ParallelStepper.*

  require(shardSize >= MinShardSize, s"shardSize must be >= $MinShardSize, got $shardSize")

  override def step(
    state: GameState,
    commands: Vector[PlayerCommand],
    rules: GameRules,
  ): F[(GameState, Vector[GameEvent])] =
    for
      preMoveResult <- sync.delay:
        val (cmdDeltas, cmdEvents) = CommandPhase.run(state, commands, rules)
        val (afterCmd, cmdReduceEvents) = Reducer.applyDeltas(state, cmdDeltas, rules)
        val (econDeltas, econEvents) = EconomyPhase.run(afterCmd, rules)
        val (afterEcon, econReduceEvents) = Reducer.applyDeltas(afterCmd, econDeltas, rules)
        (afterEcon, cmdEvents ++ cmdReduceEvents ++ econEvents ++ econReduceEvents)
      (afterEconomy, events1) = preMoveResult

      goals: Vector[TileCoord] = MovementPhase.collectGoals(afterEconomy, rules)
      flowFields <- computeFlowFieldsParallel(goals, afterEconomy, rules)

      entityIds: Vector[Int] = afterEconomy.entities.keysIterator.toVector
      shards: Vector[Vector[Int]] = entityIds.grouped(shardSize).toVector
      shardResults <- runMovementShardsParallel(shards, afterEconomy, rules, flowFields)

      finalResult <- sync.delay:
        val moveDeltas: Vector[WorldDelta] = MovementPhase.mergeShards(shardResults)
        val (afterMove, moveEvents) = Reducer.applyDeltas(afterEconomy, moveDeltas, rules)

        val (resDeltas, resEvents) = ResolutionPhase.run(afterMove, rules)
        val (afterRes, resReduceEvents) = Reducer.applyDeltas(afterMove, resDeltas, rules)

        val (spatialDeltas, spatialEvents) = SpatialPhase.run(afterRes, rules)
        val (afterSpatial, spatialReduceEvents) = Reducer.applyDeltas(afterRes, spatialDeltas, rules)

        val (finalState, tickEvents) = Reducer.applyDeltas(afterSpatial, Vector(WorldDelta.AdvanceTick), rules)
        val allEvents: Vector[GameEvent] =
          events1 ++ moveEvents ++ resEvents ++ resReduceEvents ++ spatialEvents ++ spatialReduceEvents ++ tickEvents
        (finalState, allEvents)
    yield finalResult
  end step

  private def computeFlowFieldsParallel(
    goals: Vector[TileCoord],
    state: GameState,
    rules: GameRules,
  ): F[Map[TileCoord, FlowField]] =
    if goals.size <= SingleWorkItemThreshold then
      sync.delay(MovementPhase.computeFlowFieldsSequential(goals, state, rules))
    else
      goals
        .parTraverse(goal => sync.delay(goal -> FlowField.compute(rules.map, state.dynamicBlocked, goal)))
        .map(_.toMap)
  end computeFlowFieldsParallel

  private def runMovementShardsParallel(
    shards: Vector[Vector[Int]],
    state: GameState,
    rules: GameRules,
    flowFields: Map[TileCoord, FlowField],
  ): F[Vector[MovementShardResult]] =
    if shards.size <= SingleWorkItemThreshold then
      sync.delay(shards.map(MovementPhase.runShard(_, state, rules, flowFields)))
    else
      shards.parTraverse(shard => sync.delay(MovementPhase.runShard(shard, state, rules, flowFields)))
  end runMovementShardsParallel

end ParallelStepper

object ParallelStepper:
  inline val DefaultShardSize = 64
  private inline val MinShardSize = 1
  private inline val SingleWorkItemThreshold = 1
end ParallelStepper
