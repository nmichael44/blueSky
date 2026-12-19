package bluesky.core.sim

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.*
import bluesky.core.world.VisionGrid
import scala.annotation.switch
import scala.collection.immutable.IntMap

final case class CombatShardResult(
  deltas: Vector[WorldDelta],
  events: Vector[GameEvent],
)

/** Pure, shardable combat, auto-targeting, projectile movement, and AoE splash system.
  *
  * Every armed entity reads the frozen start-of-phase `GameState`, ensuring simultaneous lethal
  * attacks trade kills fairly and enabling lock-free multi-core execution via CE3 `parTraverse`.
  */
object CombatPhase:
  private inline val TicksPerSecond = 20
  private inline val CooldownStep = 1
  private inline val ReadyCooldown = 0
  private inline val NoEntityId = -1

  private val TicksPerSecondFixed: Fixed = Fixed.fromInt(TicksPerSecond)

  /** Runs weapon cooldowns, target acquisition, and firing for a deterministic shard of entity IDs. */
  def runUnitShard(
    entityIds: Vector[Int],
    state: GameState,
    rules: GameRules,
    preAcquiredTargets: AcquiredTargets = AcquiredTargets.Empty,
  ): CombatShardResult =
    val deltas = Vector.newBuilder[WorldDelta]
    val events = Vector.newBuilder[GameEvent]

    entityIds.foreach: rawId =>
      state.entities.get(rawId) match
        case Some(base) if !state.underConstruction.contains(rawId) =>
          base.spec.weapon match
            case Some(weapon) =>
              val attackerId: EntityId = EntityId(rawId)
              val currentCombat: CombatState = state.combat.getOrElse(rawId, CombatState.Ready)
              val nextCooldown: Int = math.max(ReadyCooldown, currentCombat.cooldownTicks - CooldownStep)

              if nextCooldown > ReadyCooldown then
                deltas += WorldDelta.SetCombatState(attackerId, CombatState(nextCooldown, currentCombat.targetId))
              else
                val targetOpt: Option[(EntityId, EntityBase)] =
                  resolveTarget(attackerId, base, weapon, state, preAcquiredTargets)

                targetOpt match
                  case Some((targetId, targetBase)) =>
                    val effectiveRange: Fixed = weapon.range + base.transform.radius + targetBase.transform.radius
                    val distSq: Fixed = base.transform.position.distanceSquaredTo(targetBase.transform.position)

                    if distSq <= effectiveRange.squared then
                      deltas += WorldDelta.SetCombatState(
                        attackerId,
                        CombatState(weapon.cooldownTicks, Some(targetId)),
                      )
                      if weapon.isProjectile then
                        deltas += WorldDelta.SpawnProjectile(
                          owner = base.owner,
                          startPos = base.transform.position,
                          targetPos = targetBase.transform.position,
                          targetId = Some(targetId),
                          speed = weapon.projectileSpeed,
                          damage = weapon.damage,
                          splashRadius = weapon.splashRadius,
                        )
                      else
                        deltas += WorldDelta.DealDamage(targetId, weapon.damage)
                      events += GameEvent.WeaponFired(
                        attackerId,
                        targetId,
                        base.transform.position,
                        targetBase.transform.position,
                      )
                    else if nextCooldown != currentCombat.cooldownTicks || currentCombat.targetId != Some(targetId) then
                      deltas += WorldDelta.SetCombatState(attackerId, CombatState(nextCooldown, Some(targetId)))

                  case None =>
                    if nextCooldown != currentCombat.cooldownTicks || currentCombat.targetId.isDefined then
                      deltas += WorldDelta.SetCombatState(attackerId, CombatState(nextCooldown, None))
            case None => ()
        case _ => ()

    CombatShardResult(deltas.result(), events.result())
  end runUnitShard

  /** Advances all in-flight projectiles, resolving direct hits and AoE splash impacts. */
  def stepProjectiles(state: GameState): (Vector[WorldDelta], Vector[GameEvent]) =
    if state.projectiles.isEmpty then (Vector.empty, Vector.empty)
    else
      val deltas = Vector.newBuilder[WorldDelta]
      val events = Vector.newBuilder[GameEvent]
      var surviving: IntMap[Projectile] = IntMap.empty

      state.projectiles.foreach: (rawId, proj) =>
        val aimPos: Vec2 = proj.targetId
          .flatMap(state.entityOf)
          .map(_.transform.position)
          .getOrElse(proj.targetPos)

        val toTarget: Vec2 = aimPos - proj.position
        val stepDist: Fixed = proj.speed / TicksPerSecondFixed

        if toTarget.lengthSquared <= stepDist.squared then
          // Impact!
          if proj.splashRadius.isPositive then
            val victims: Vector[EntityId] = state.spatialGrid.queryRadius(aimPos, proj.splashRadius, state.entities)
            victims.foreach: victimId =>
              if state.vitals.contains(victimId.value) then
                deltas += WorldDelta.DealDamage(victimId, proj.damage)
          else
            proj.targetId.foreach: tid =>
              if state.vitals.contains(tid.value) then
                deltas += WorldDelta.DealDamage(tid, proj.damage)
          events += GameEvent.ProjectileImpacted(aimPos, proj.splashRadius)
        else
          val nextPos: Vec2 = proj.position + (toTarget.normalized * stepDist)
          surviving = surviving.updated(rawId, proj.copy(position = nextPos, targetPos = aimPos))

      deltas += WorldDelta.BatchUpdateProjectiles(surviving)
      (deltas.result(), events.result())
  end stepProjectiles

  /** Sequential entry point used by pure `Simulation.step`. */
  def run(
    state: GameState,
    rules: GameRules,
    preAcquiredTargets: AcquiredTargets = AcquiredTargets.Empty,
  ): (Vector[WorldDelta], Vector[GameEvent]) =
    val allIds: Vector[Int] = state.entities.keysIterator.toVector
    val unitResult: CombatShardResult = runUnitShard(allIds, state, rules, preAcquiredTargets)
    val (projDeltas, projEvents) = stepProjectiles(state)
    (unitResult.deltas ++ projDeltas, unitResult.events ++ projEvents)
  end run

  /** Finds the nearest visible living enemy within `searchRange` of `base` (using zero-allocation `SpatialGrid`). */
  def findNearestEnemy(
    selfBase: EntityBase,
    searchRange: Fixed,
    state: GameState,
  ): Option[(EntityId, EntityBase)] =
    val selfOwner: PlayerId = selfBase.owner
    val visionOpt: Option[VisionGrid] = state.fogOfWar.get(selfOwner.value)
    var bestId: Int = NoEntityId
    var bestBase: EntityBase | Null = null
    var bestDistSq: Fixed = Fixed.MaxValue

    state.spatialGrid.foreachInRadius(selfBase.transform.position, searchRange, state.entities):
      (rawId, otherBase, distSq) =>
        if !otherBase.owner.isNeutral && otherBase.owner != selfOwner then
          val isBetter: Boolean =
            bestId == NoEntityId || distSq < bestDistSq || (distSq == bestDistSq && rawId < bestId)
          if isBetter &&
            state.vitals.get(rawId).exists(_.isAlive) &&
            isPositionVisibleTo(otherBase.transform.position, visionOpt)
          then
            bestId = rawId
            bestBase = otherBase
            bestDistSq = distSq

    if bestId == NoEntityId then None
    else Some((EntityId(bestId), bestBase.nn))
  end findNearestEnemy

  private def resolveTarget(
    attackerId: EntityId,
    attackerBase: EntityBase,
    weapon: WeaponSpec,
    state: GameState,
    preAcquiredTargets: AcquiredTargets,
  ): Option[(EntityId, EntityBase)] =
    val currentOrder: Option[UnitOrder] = state.orders.get(attackerId.value).flatMap(_.current)
    currentOrder match
      case None =>
        findNearestEnemy(attackerBase, weapon.acquisitionRange, state)
      case Some(order) =>
        (order.tag: @switch) match
          case UnitOrder.TagAttack =>
            val targetId: EntityId = order.asInstanceOf[UnitOrder.Attack].targetId
            state.entityOf(targetId)
              .filter(other => isHostileLivingTarget(attackerBase.owner, targetId, other, state))
              .map(targetId -> _)
          case UnitOrder.TagMoveTo | UnitOrder.TagGather | UnitOrder.TagBuild =>
            None
          case UnitOrder.TagAttackMove | UnitOrder.TagPatrol =>
            val cached: Int = preAcquiredTargets.lookup(attackerId.value)
            if cached == AcquiredTargets.NotScanned then
              findNearestEnemy(attackerBase, weapon.acquisitionRange, state)
            else if cached == AcquiredTargets.NoTarget then
              None
            else
              val targetId: EntityId = EntityId(cached)
              state.entityOf(targetId)
                .filter(other => isHostileLivingTarget(attackerBase.owner, targetId, other, state))
                .map(targetId -> _)
          case UnitOrder.TagHoldPosition =>
            findNearestEnemy(attackerBase, weapon.range + attackerBase.transform.radius, state)
          case UnitOrder.TagStop =>
            findNearestEnemy(attackerBase, weapon.acquisitionRange, state)
          case other =>
            throw IllegalStateException(s"Unhandled UnitOrder tag: $other")
  end resolveTarget

  private def isHostileLivingTarget(
    attackerOwner: PlayerId,
    targetId: EntityId,
    targetBase: EntityBase,
    state: GameState,
  ): Boolean =
    !targetBase.owner.isNeutral &&
    targetBase.owner != attackerOwner &&
    state.vitals.get(targetId.value).exists(_.isAlive) &&
    isPositionVisibleTo(targetBase.transform.position, state.fogOfWar.get(attackerOwner.value))
  end isHostileLivingTarget

  private def isPositionVisibleTo(pos: Vec2, visionOpt: Option[VisionGrid]): Boolean =
    visionOpt match
      case None         => true
      case Some(vision) => vision.isPositionVisible(pos)
  end isPositionVisibleTo

end CombatPhase
