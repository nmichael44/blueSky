package bluesky.engine

import bluesky.core.model.{ GameRules, GameState, PlayerId, TileCoord }
import bluesky.core.sim.*
import bluesky.core.util.VectorConcat
import bluesky.core.world.FlowFieldCache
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
        (afterEcon, VectorConcat.concat(cmdEvents, cmdReduceEvents, econEvents, econReduceEvents))
      (afterEconomy, events1) = preMoveResult

      standing <- sync.delay(StandingUnits.of(afterEconomy))
      routeResult <- computeRoutesParallel(afterEconomy, standing, rules)
      (routes, updatedCachesOpt) = routeResult

      entityIds: Vector[Int] = afterEconomy.entities.keysIterator.toVector
      moveShards: Vector[Vector[Int]] = entityIds.grouped(shardSize).toVector
      moveShardResults <- runMovementShardsParallel(moveShards, afterEconomy, standing, rules, routes)

      afterMoveResult <- sync.delay:
        val moveDeltas: Vector[WorldDelta] = MovementPhase.mergeShards(moveShardResults)
        val allMoveDeltas: Vector[WorldDelta] =
          moveDeltas ++ updatedCachesOpt.map(WorldDelta.SetFlowFieldCaches(_))
        val acquiredTargets: AcquiredTargets = MovementPhase.mergeAcquiredTargets(moveShardResults)
        val (afterMove, moveReduceEvents) = Reducer.applyDeltas(afterEconomy, allMoveDeltas, rules)
        (afterMove, VectorConcat.concat(moveShardResults.flatMap(_.events), moveReduceEvents), acquiredTargets)
      (afterMove, moveEvents, acquiredTargets) = afterMoveResult

      combatEntityIds: Vector[Int] = afterMove.entities.keysIterator.toVector
      combatShards: Vector[Vector[Int]] = combatEntityIds.grouped(shardSize).toVector
      combatShardResults <- runCombatShardsParallel(combatShards, afterMove, rules, acquiredTargets)

      afterSpatialResult <- sync.delay:
        val combatUnitDeltas: Vector[WorldDelta] = combatShardResults.flatMap(_.deltas)
        val combatUnitEvents: Vector[GameEvent] = combatShardResults.flatMap(_.events)
        val (projDeltas, projEvents) = CombatPhase.stepProjectiles(afterMove)
        val (afterCombat, combatReduceEvents) =
          Reducer.applyDeltas(afterMove, VectorConcat.concat(combatUnitDeltas, projDeltas), rules)

        val (resDeltas, resEvents) = ResolutionPhase.run(afterCombat, rules)
        val (afterRes, resReduceEvents) = Reducer.applyDeltas(afterCombat, resDeltas, rules)

        val (spatialDeltas, spatialEvents) = SpatialPhase.run(afterRes, rules)
        val (afterSpatial, spatialReduceEvents) = Reducer.applyDeltas(afterRes, spatialDeltas, rules)
        val midEvents: Vector[GameEvent] =
          VectorConcat.concat(
            combatUnitEvents,
            projEvents,
            combatReduceEvents,
            resEvents,
            resReduceEvents,
            spatialEvents,
            spatialReduceEvents,
          )
        (afterSpatial, midEvents)
      (afterSpatial, midEvents) = afterSpatialResult

      visions <- computeVisionParallel(afterSpatial, rules)

      finalResult <- sync.delay:
        val (afterVision, visionEvents) =
          Reducer.applyDeltas(afterSpatial, Vector(VisionPhase.merge(visions)), rules)
        val (finalState, tickEvents) = Reducer.applyDeltas(afterVision, Vector(WorldDelta.AdvanceTick), rules)
        (finalState, VectorConcat.concat(events1, moveEvents, midEvents, visionEvents, tickEvents))
    yield finalResult
  end step

  private def computeRoutesParallel(
    state: GameState,
    standing: StandingUnits,
    rules: GameRules,
  ): F[(IntMap[PlayerRoutes], Option[IntMap[FlowFieldCache]])] =
    sync.defer:
      val goals: IntMap[Vector[TileCoord]] = MovementPhase.collectGoals(state, standing, rules)
      val plans: Vector[RoutePlan] = MovementPhase.planRoutes(goals, state, standing, rules)
      val requests: Vector[FlowFieldRequest] = MovementPhase.flowFieldRequests(plans, rules)
      if requests.size <= SingleWorkItemThreshold then
        sync.delay:
          MovementPhase.finishRoutes(plans, requests.map(MovementPhase.computeFlowField(_, rules)), state, rules)
      else
        requests
          .parTraverse(request => sync.delay(MovementPhase.computeFlowField(request, rules)))
          .map(MovementPhase.finishRoutes(plans, _, state, rules))
  end computeRoutesParallel

  private def runMovementShardsParallel(
    shards: Vector[Vector[Int]],
    state: GameState,
    standing: StandingUnits,
    rules: GameRules,
    routes: IntMap[PlayerRoutes],
  ): F[Vector[MovementShardResult]] =
    if shards.size <= SingleWorkItemThreshold then
      sync.delay(shards.map(MovementPhase.runShard(_, state, standing, rules, routes)))
    else
      shards.parTraverse(shard => sync.delay(MovementPhase.runShard(shard, state, standing, rules, routes)))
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
  ): F[Vector[(Int, PlayerVision)]] =
    val playerIds: Vector[Int] = state.players.keysIterator.toVector
    def visionOf(rawId: Int): (Int, PlayerVision) =
      rawId -> VisionPhase.runForPlayer(PlayerId(rawId), state, rules)
    end visionOf

    if playerIds.size <= SingleWorkItemThreshold then sync.delay(playerIds.map(visionOf))
    else playerIds.parTraverse(rawId => sync.delay(visionOf(rawId)))
  end computeVisionParallel

end ParallelStepper

object ParallelStepper:
  inline val DefaultShardSize = 64
  private inline val MinShardSize = 1
  private inline val SingleWorkItemThreshold = 1
end ParallelStepper
