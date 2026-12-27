package bluesky.ai

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.*
import bluesky.core.sim.{ CommandPayload, PlayerCommand }
import bluesky.core.world.VisionGrid
import bluesky.engine.{ LocalCommandQueue, SimulationEngine }
import cats.effect.Temporal
import cats.syntax.flatMap.*
import cats.syntax.foldable.*
import cats.syntax.functor.*
import scala.concurrent.duration.{ DurationLong, FiniteDuration }

final case class BotConfig(
  playerId: PlayerId,
  attackTargetFallback: Vec2,
  targetWorkers: Int = BotConfig.DefaultTargetWorkers,
  attackWaveSize: Int = BotConfig.DefaultAttackWaveSize,
  thinkInterval: FiniteDuration = BotConfig.DefaultThinkInterval,
)

object BotConfig:
  inline val DefaultTargetWorkers = 6
  inline val DefaultAttackWaveSize = 8
  private inline val DefaultThinkMillis = 500L

  val DefaultThinkInterval: FiniteDuration = DefaultThinkMillis.millis
end BotConfig

/** Asynchronous Cats Effect 3 AI bot fiber reading fog-filtered snapshots and emitting `PlayerCommand`s. */
final class SkirmishBot[F[_]: { Temporal as temporal }](
  config: BotConfig,
  rules: GameRules,
  engine: SimulationEngine[F],
  commandQueue: LocalCommandQueue[F],
):
  private val sleepThinkInterval: F[Unit] = temporal.sleep(config.thinkInterval)

  val thinkOnce: F[Boolean] =
    for
      frame <- engine.snapshots.get
      state: GameState = frame.current
      keepRunning <-
        if state.outcome.isOver then temporal.pure(false)
        else
          val view: GameState = FogView.forPlayer(state, config.playerId)
          val commands: Vector[PlayerCommand] = SkirmishBot.decide(view, config, rules)
          commands.traverse_(commandQueue.submit).as(true)
    yield keepRunning
  end thinkOnce

  /** Runs the AI thinker loop on its own CE3 fiber until the match ends or the fiber is cancelled. */
  val runUntilMatchEnds: F[Unit] =
    def loop: F[Unit] =
      thinkOnce.flatMap: keepRunning =>
        if keepRunning then sleepThinkInterval >> loop
        else temporal.unit
    end loop

    loop
  end runUntilMatchEnds

end SkirmishBot

object SkirmishBot:
  private inline val BaseDefenseRadiusTiles = 16
  private inline val NoThreatIndex = -1

  private val BaseDefenseRadiusSq: Fixed = Fixed.fromInt(BaseDefenseRadiusTiles).squared

  /** Pure AI decision function operating exclusively on a fog-filtered `GameState` view. */
  def decide(
    view: GameState,
    config: BotConfig,
    rules: GameRules,
  ): Vector[PlayerCommand] =
    val playerId: PlayerId = config.playerId
    val tick: Tick = view.tick
    val cmds = Vector.newBuilder[PlayerCommand]

    val friendlyUnits: Vector[(EntityId, EntityBase, UnitSpec)] =
      view.entities.iterator
        .collect:
          case (rawId, base) if base.owner == playerId && !base.spec.isResource =>
            (EntityId(rawId), base, base.spec)
        .toVector

    // 1. Send idle workers to gather nearest mineral patch
    val mineralNodes: Vector[(EntityId, EntityBase)] =
      view.resources.iterator
        .collect:
          case (rawId, node) if node.kind == ResourceKind.Minerals && !node.isDepleted =>
            view.entities.get(rawId).map(EntityId(rawId) -> _)
        .flatten
        .toVector

    if mineralNodes.nonEmpty then
      friendlyUnits.foreach: (id, base, spec) =>
        val isIdleWorker: Boolean =
          spec.isWorker &&
            !view.harvesters.contains(id.value) &&
            view.orders.get(id.value).forall(_.isEmpty)
        if isIdleWorker then
          mineralNodes
            .minByOption((_, resBase) => resBase.transform.position.distanceSquaredTo(base.transform.position))
            .foreach: (mineralId, _) =>
              cmds += PlayerCommand(
                tick,
                playerId,
                CommandPayload.IssueOrder(Vector(id), UnitOrder.Gather(mineralId), queued = false),
              )

    // 2. Train workers / combat units from idle completed production buildings
    val currentWorkerCount: Int = friendlyUnits.count((_, _, spec) => spec.isWorker)
    view.playerOf(playerId).foreach: player =>
      var budgetMinerals: Int = player.minerals
      var budgetGas: Int = player.gas
      var projectedSupplyUsed: Int = player.supplyUsed

      friendlyUnits.foreach: (id, _, spec) =>
        val isIdleProducer: Boolean =
          spec.trainableKinds.nonEmpty &&
            !view.underConstruction.contains(id.value) &&
            view.producers.get(id.value).forall(_.isEmpty)
        if isIdleProducer then
          val chosenSpecOpt: Option[UnitSpec] =
            spec.trainableKinds
              .flatMap(rules.specOf)
              .find: candidate =>
                val wantCandidate: Boolean =
                  if candidate.isWorker then currentWorkerCount < config.targetWorkers
                  else true
                val prereqsMet: Boolean = candidate.prerequisites.forall(view.hasCompletedBuilding(playerId, _))
                val affordable: Boolean = budgetMinerals >= candidate.mineralCost && budgetGas >= candidate.gasCost
                val hasSupply: Boolean =
                  candidate.supplyCost <= 0 || (projectedSupplyUsed + candidate.supplyCost <= player.supplyCap)
                wantCandidate && prereqsMet && affordable && hasSupply

          chosenSpecOpt.foreach: unitSpec =>
            budgetMinerals -= unitSpec.mineralCost
            budgetGas -= unitSpec.gasCost
            projectedSupplyUsed += unitSpec.supplyCost
            cmds += PlayerCommand(tick, playerId, CommandPayload.TrainUnit(id, unitSpec.kind))

    // 3. Defend any own building or launch coordinated AttackMove wave
    val visionOpt: Option[VisionGrid] = view.fogOfWar.get(playerId.value)

    val visibleEnemies: Vector[(EntityId, EntityBase)] =
      view.entities.iterator
        .collect:
          case (rawId, base)
              if !base.owner.isNeutral &&
                base.owner != playerId &&
                view.vitals.get(rawId).exists(_.isAlive) &&
                visionOpt.forall(_.isPositionVisible(base.transform.position)) =>
            (EntityId(rawId), base)
        .toVector

    val idleCombatIds: Vector[EntityId] =
      friendlyUnits.collect:
        case (id, _, spec)
            if spec.weapon.isDefined &&
              !spec.isWorker &&
              !spec.isBuilding &&
              view.orders.get(id.value).forall(_.isEmpty) =>
          id

    if idleCombatIds.nonEmpty then
      val baseThreatOpt: Option[Vec2] =
        if visibleEnemies.isEmpty then None
        else
          val friendlyBuildingPositions: Vector[Vec2] =
            friendlyUnits.collect:
              case (_, base, spec) if spec.isBuilding => base.transform.position
          nearestBaseThreat(friendlyBuildingPositions, visibleEnemies)

      baseThreatOpt match
        case Some(threatPos) =>
          cmds += PlayerCommand(
            tick,
            playerId,
            CommandPayload.IssueOrder(idleCombatIds, UnitOrder.AttackMove(threatPos), queued = false),
          )
        case None if idleCombatIds.size >= config.attackWaveSize =>
          val attackPos: Vec2 =
            visibleEnemies.headOption.map(_._2.transform.position).getOrElse(config.attackTargetFallback)
          cmds += PlayerCommand(
            tick,
            playerId,
            CommandPayload.IssueOrder(idleCombatIds, UnitOrder.AttackMove(attackPos), queued = false),
          )
        case None => ()

    cmds.result()
  end decide

  private def nearestBaseThreat(
    buildingPositions: Vector[Vec2],
    enemies: Vector[(EntityId, EntityBase)],
  ): Option[Vec2] =
    if buildingPositions.isEmpty || enemies.isEmpty then None
    else
      var bestIndex: Int = NoThreatIndex
      var bestDistSq: Fixed = BaseDefenseRadiusSq
      var bestId: Int = Int.MaxValue
      var e: Int = 0
      while e < enemies.length do
        val (enemyId, enemyBase) = enemies(e)
        val enemyPos: Vec2 = enemyBase.transform.position
        var b: Int = 0
        while b < buildingPositions.length do
          val distSq: Fixed = enemyPos.distanceSquaredTo(buildingPositions(b))
          if distSq <= BaseDefenseRadiusSq then
            val isBetter: Boolean =
              bestIndex == NoThreatIndex ||
                distSq < bestDistSq ||
                (distSq == bestDistSq && enemyId.value < bestId)
            if isBetter then
              bestIndex = e
              bestDistSq = distSq
              bestId = enemyId.value
          b += 1
        e += 1
      if bestIndex != NoThreatIndex then Some(enemies(bestIndex)._2.transform.position)
      else None
  end nearestBaseThreat

end SkirmishBot
