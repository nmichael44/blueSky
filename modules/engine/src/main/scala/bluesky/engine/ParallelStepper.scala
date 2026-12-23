package bluesky.engine

import bluesky.core.model.{ GameRules, GameState, PlayerId, TileCoord }
import bluesky.core.sim.*
import bluesky.core.world.{ FlowField, FlowFieldCache, VisionGrid }
import cats.{ Applicative, Parallel }
import cats.effect.Sync
import cats.syntax.flatMap.*
import cats.syntax.functor.*
import cats.syntax.parallel.*
import scala.collection.immutable.IntMap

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
  * Fans out flow-field generation, entity movement/steering shards, combat target acquisition shards,
  * and per-player Fog of War grids across CPU cores over the frozen immutable `GameState`, then
  * merges results in strict deterministic order before applying `Reducer` — producing bit-identical
  * state to `SequentialStepper`.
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
      flowResult <- computeFlowFieldsParallel(goals, afterEconomy, rules)
      (flowFields, updatedCacheOpt) = flowResult

      entityIds: Vector[Int] = afterEconomy.entities.keysIterator.toVector
      moveShards: Vector[Vector[Int]] = entityIds.grouped(shardSize).toVector
      moveShardResults <- runMovementShardsParallel(moveShards, afterEconomy, rules, flowFields)

      afterMoveResult <- sync.delay:
        val moveDeltas: Vector[WorldDelta] = MovementPhase.mergeShards(moveShardResults)
        val allMoveDeltas: Vector[WorldDelta] = updatedCacheOpt match
          case Some(cache) => moveDeltas :+ WorldDelta.SetFlowFieldCache(cache)
          case None        => moveDeltas
        val acquiredTargets: AcquiredTargets = MovementPhase.mergeAcquiredTargets(moveShardResults)
        val (afterMove, moveReduceEvents) = Reducer.applyDeltas(afterEconomy, allMoveDeltas, rules)
        (afterMove, moveShardResults.flatMap(_.events) ++ moveReduceEvents, acquiredTargets)
      (afterMove, moveEvents, acquiredTargets) = afterMoveResult

      combatEntityIds: Vector[Int] = afterMove.entities.keysIterator.toVector
      combatShards: Vector[Vector[Int]] = combatEntityIds.grouped(shardSize).toVector
      combatShardResults <- runCombatShardsParallel(combatShards, afterMove, rules, acquiredTargets)

      afterSpatialResult <- sync.delay:
        val combatUnitDeltas: Vector[WorldDelta] = combatShardResults.flatMap(_.deltas)
        val combatUnitEvents: Vector[GameEvent] = combatShardResults.flatMap(_.events)
        val (projDeltas, projEvents) = CombatPhase.stepProjectiles(afterMove)
        val (afterCombat, combatReduceEvents) = Reducer.applyDeltas(afterMove, combatUnitDeltas ++ projDeltas, rules)

        val (resDeltas, resEvents) = ResolutionPhase.run(afterCombat, rules)
        val (afterRes, resReduceEvents) = Reducer.applyDeltas(afterCombat, resDeltas, rules)

        val (spatialDeltas, spatialEvents) = SpatialPhase.run(afterRes, rules)
        val (afterSpatial, spatialReduceEvents) = Reducer.applyDeltas(afterRes, spatialDeltas, rules)
        val midEvents: Vector[GameEvent] =
          combatUnitEvents ++ projEvents ++ combatReduceEvents ++
            resEvents ++ resReduceEvents ++ spatialEvents ++ spatialReduceEvents
        (afterSpatial, midEvents)
      (afterSpatial, midEvents) = afterSpatialResult

      visionGrids <- computeVisionParallel(afterSpatial, rules)

      finalResult <- sync.delay:
        val (afterVision, visionEvents) =
          Reducer.applyDeltas(afterSpatial, Vector(WorldDelta.SetFogOfWar(visionGrids)), rules)
        val (finalState, tickEvents) = Reducer.applyDeltas(afterVision, Vector(WorldDelta.AdvanceTick), rules)
        (finalState, events1 ++ moveEvents ++ midEvents ++ visionEvents ++ tickEvents)
    yield finalResult
  end step

  private def computeFlowFieldsParallel(
    goals: Vector[TileCoord],
    state: GameState,
    rules: GameRules,
  ): F[(Map[TileCoord, FlowField], Option[FlowFieldCache])] =
    sync.defer:
      val (hits, misses) = MovementPhase.partitionCachedGoals(goals, state, rules)
      if misses.isEmpty then sync.pure((hits, None))
      else if misses.size <= SingleWorkItemThreshold then
        sync.delay(MovementPhase.resolveFlowFieldsSequential(goals, state, rules))
      else
        val passable: IArray[Boolean] = FlowField.buildPassabilityMask(rules.map, state.dynamicBlocked)
        misses
          .parTraverse(goal => sync.delay(goal -> FlowField.computeWithMask(rules.map, passable, goal)))
          .map: computed =>
            val activeKeys: Vector[Int] = goals.map(g => rules.map.indexOf(g.x, g.y))
            val updatedCache: FlowFieldCache =
              state.flowFieldCache.putAll(state.obstacleVersion, state.tick.value, computed, activeKeys, rules.map)
            (hits ++ computed, Some(updatedCache))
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

  private def runCombatShardsParallel(
    shards: Vector[Vector[Int]],
    state: GameState,
    rules: GameRules,
    preAcquiredTargets: AcquiredTargets,
  ): F[Vector[CombatShardResult]] =
    if shards.size <= SingleWorkItemThreshold then
      sync.delay(shards.map(CombatPhase.runUnitShard(_, state, rules, preAcquiredTargets)))
    else
      shards.parTraverse(shard => sync.delay(CombatPhase.runUnitShard(shard, state, rules, preAcquiredTargets)))
  end runCombatShardsParallel

  private def computeVisionParallel(
    state: GameState,
    rules: GameRules,
  ): F[IntMap[VisionGrid]] =
    val playerIds: Vector[Int] = state.players.keysIterator.toVector
    if playerIds.size <= SingleWorkItemThreshold then
      sync.delay(
        playerIds.foldLeft(IntMap.empty[VisionGrid]): (acc, rawId) =>
          acc.updated(rawId, VisionPhase.runForPlayer(PlayerId(rawId), state, rules)),
      )
    else
      playerIds
        .parTraverse(rawId => sync.delay(rawId -> VisionPhase.runForPlayer(PlayerId(rawId), state, rules)))
        .map(entries => entries.foldLeft(IntMap.empty[VisionGrid])((acc, pair) => acc.updated(pair._1, pair._2)))
  end computeVisionParallel

end ParallelStepper

object ParallelStepper:
  inline val DefaultShardSize = 64
  private inline val MinShardSize = 1
  private inline val SingleWorkItemThreshold = 1
end ParallelStepper
