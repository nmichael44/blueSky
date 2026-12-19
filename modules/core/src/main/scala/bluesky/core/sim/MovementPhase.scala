package bluesky.core.sim

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.*
import bluesky.core.world.{ FlowField, FlowFieldCache, StaticMap, VisionGrid }
import scala.annotation.switch
import scala.collection.immutable.BitSet
import scala.collection.mutable.{ ArrayBuilder, Builder }

final case class MovementShardResult(
  transforms: Vector[(Int, Transform)],
  velocities: Vector[(Int, Vec2)],
  orders: Vector[(Int, OrderQueue)],
  acquiredTargets: AcquiredTargets = AcquiredTargets.Empty,
)

/** Pure, shardable movement, flow-field steering, and local boids separation phase.
  *
  * Exposes `collectGoals`, `runShard`, and `mergeShards` so `engine` can execute flow-field
  * generation and entity steering across all CPU cores via Cats Effect `Parallel` (`parTraverse`)
  * while producing bit-identical results to sequential execution.
  */
object MovementPhase:
  private inline val TicksPerSecond = 20
  private inline val ArrivalThresholdNum = 1L
  private inline val ArrivalThresholdDen = 4L
  private inline val SeparationWeightNum = 3L
  private inline val SeparationWeightDen = 2L
  private inline val IdleSeparationScaleNum = 1L
  private inline val IdleSeparationScaleDen = 2L
  private inline val SeparationMarginNum = 1L
  private inline val SeparationMarginDen = 8L
  private inline val ParityBitX = 1
  private inline val ParityBitY = 2
  private inline val ZeroInt = 0
  private inline val SingleShard = 1

  private val TicksPerSecondFixed: Fixed = Fixed.fromInt(TicksPerSecond)
  private val ArrivalThreshold: Fixed = Fixed.fromRatio(ArrivalThresholdNum, ArrivalThresholdDen)
  private val ArrivalThresholdSq: Fixed = ArrivalThreshold.squared
  private val SeparationWeight: Fixed = Fixed.fromRatio(SeparationWeightNum, SeparationWeightDen)
  private val IdleSeparationScale: Fixed = Fixed.fromRatio(IdleSeparationScaleNum, IdleSeparationScaleDen)
  private val SeparationMargin: Fixed = Fixed.fromRatio(SeparationMarginNum, SeparationMarginDen)
  private val OverlapNudgeUnit: Vec2 = Vec2(Fixed.One, Fixed.Half).normalized

  /** Collects distinct destination tiles required by moving ground units in deterministic `(y, x)` order. */
  def collectGoals(state: GameState, rules: GameRules): Vector[TileCoord] =
    val seen = scala.collection.mutable.HashSet.empty[TileCoord]
    val builder = Vector.newBuilder[TileCoord]

    state.orders.foreach: (rawId, queue) =>
      val targetOpt: Option[Vec2] = queue.current.flatMap: order =>
        (order.tag: @switch) match
          case UnitOrder.TagMoveTo     => Some(order.asInstanceOf[UnitOrder.MoveTo].target)
          case UnitOrder.TagAttackMove => Some(order.asInstanceOf[UnitOrder.AttackMove].target)
          case UnitOrder.TagPatrol     => Some(order.asInstanceOf[UnitOrder.Patrol].target)
          case UnitOrder.TagAttack =>
            val targetId: EntityId = order.asInstanceOf[UnitOrder.Attack].targetId
            for
              attacker <- state.entities.get(rawId)
              target <- state.entityOf(targetId)
              if state.fogOfWar.get(attacker.owner.value).forall(_.isPositionVisible(target.transform.position))
            yield target.transform.position
          case _ => None
      targetOpt.foreach: target =>
        state.entities.get(rawId).foreach: base =>
          val isMovingGround: Boolean =
            base.spec.moveSpeed.isPositive && base.spec.layer == MovementLayer.Ground
          if isMovingGround then
            val goalTile: TileCoord = rules.map.worldToTile(target)
            if seen.add(goalTile) then builder += goalTile

    builder.result().sortBy(c => (c.y, c.x))
  end collectGoals

  /** Partitions required `goals` into cached `FlowField` hits and uncached misses for `state.obstacleVersion`. */
  def partitionCachedGoals(
    goals: Vector[TileCoord],
    state: GameState,
    rules: GameRules,
  ): (Map[TileCoord, FlowField], Vector[TileCoord]) =
    val hits = Map.newBuilder[TileCoord, FlowField]
    val misses = Vector.newBuilder[TileCoord]
    val cache: FlowFieldCache = state.flowFieldCache
    val version: Int = state.obstacleVersion
    val map: StaticMap = rules.map

    goals.foreach: goal =>
      val key: Int = map.indexOf(goal.x, goal.y)
      cache.get(key, version) match
        case Some(field) => hits += (goal -> field)
        case None        => misses += goal

    (hits.result(), misses.result())
  end partitionCachedGoals

  /** Computes uncached flow fields sequentially, reusing valid entries from `state.flowFieldCache`. */
  def resolveFlowFieldsSequential(
    goals: Vector[TileCoord],
    state: GameState,
    rules: GameRules,
  ): (Map[TileCoord, FlowField], Option[FlowFieldCache]) =
    val (hits, misses) = partitionCachedGoals(goals, state, rules)
    if misses.isEmpty then (hits, None)
    else
      val passable: IArray[Boolean] = FlowField.buildPassabilityMask(rules.map, state.dynamicBlocked)
      val computed: Vector[(TileCoord, FlowField)] =
        misses.map(goal => goal -> FlowField.computeWithMask(rules.map, passable, goal))
      val activeKeys: Vector[Int] = goals.map(g => rules.map.indexOf(g.x, g.y))
      val updatedCache: FlowFieldCache =
        state.flowFieldCache.putAll(state.obstacleVersion, state.tick.value, computed, activeKeys, rules.map)
      (hits ++ computed, Some(updatedCache))
  end resolveFlowFieldsSequential

  /** Computes all required flow fields sequentially (reusing valid cache entries). */
  def computeFlowFieldsSequential(
    goals: Vector[TileCoord],
    state: GameState,
    rules: GameRules,
  ): Map[TileCoord, FlowField] =
    resolveFlowFieldsSequential(goals, state, rules)._1
  end computeFlowFieldsSequential

  /** Runs movement and local separation for a deterministic slice of entity IDs. */
  def runShard(
    entityIds: Vector[Int],
    state: GameState,
    rules: GameRules,
    flowFields: Map[TileCoord, FlowField],
  ): MovementShardResult =
    val runner: ShardRunner = ShardRunner(state, rules, flowFields)
    entityIds.foreach(runner.stepEntity)
    runner.result()
  end runShard

  private final class ShardRunner(
    state: GameState,
    rules: GameRules,
    flowFields: Map[TileCoord, FlowField],
  ):
    private val transformUpdates: Builder[(Int, Transform), Vector[(Int, Transform)]] =
      Vector.newBuilder[(Int, Transform)]
    private val velocityUpdates: Builder[(Int, Vec2), Vector[(Int, Vec2)]] = Vector.newBuilder[(Int, Vec2)]
    private val orderUpdates: Builder[(Int, OrderQueue), Vector[(Int, OrderQueue)]] =
      Vector.newBuilder[(Int, OrderQueue)]
    private val acquiredAttackers: ArrayBuilder.ofInt = new ArrayBuilder.ofInt
    private val acquiredEnemyIds: ArrayBuilder.ofInt = new ArrayBuilder.ofInt

    def stepEntity(rawId: Int): Unit =
      state.entities.get(rawId) match
        case Some(base) if base.spec.moveSpeed.isPositive =>
          val queue: OrderQueue = state.orders.getOrElse(rawId, OrderQueue.Empty)
          queue.current match
            case None =>
              idleSeparate(rawId, base)
            case Some(order) =>
              (order.tag: @switch) match
                case UnitOrder.TagHoldPosition =>
                  clearVelocity(rawId)

                case UnitOrder.TagMoveTo =>
                  stepToWaypoint(rawId, base, order.asInstanceOf[UnitOrder.MoveTo].target, queue)

                case UnitOrder.TagAttackMove =>
                  val target: Vec2 = order.asInstanceOf[UnitOrder.AttackMove].target
                  scanEnemyForMove(rawId, base) match
                    case Some((_, enemyBase)) => engageOrChase(rawId, base, enemyBase)
                    case None                 => stepToWaypoint(rawId, base, target, queue)

                case UnitOrder.TagPatrol =>
                  stepPatrol(rawId, base, order.asInstanceOf[UnitOrder.Patrol], queue)

                case UnitOrder.TagAttack =>
                  val targetId: EntityId = order.asInstanceOf[UnitOrder.Attack].targetId
                  val visionOpt: Option[VisionGrid] = state.fogOfWar.get(base.owner.value)
                  state.entityOf(targetId) match
                    case Some(targetBase)
                        if state.vitals.get(targetId.value).exists(_.isAlive) &&
                          visionOpt.forall(_.isPositionVisible(targetBase.transform.position)) =>
                      engageOrChase(rawId, base, targetBase)
                    case _ =>
                      orderUpdates += (rawId -> queue.pop)
                      clearVelocity(rawId)

                case _ =>
                  idleSeparate(rawId, base)
        case _ => ()
    end stepEntity

    def result(): MovementShardResult =
      MovementShardResult(
        transforms = transformUpdates.result(),
        velocities = velocityUpdates.result(),
        orders = orderUpdates.result(),
        acquiredTargets = AcquiredTargets.fromSortedArrays(acquiredAttackers.result(), acquiredEnemyIds.result()),
      )
    end result

    private def stepPatrol(rawId: Int, base: EntityBase, patrol: UnitOrder.Patrol, queue: OrderQueue): Unit =
      val origin: Vec2 = patrol.returnPoint.getOrElse(base.transform.position)
      val workingQueue: OrderQueue =
        if patrol.returnPoint.isDefined then queue
        else
          val stamped: OrderQueue = queue.replaceHead(UnitOrder.Patrol(patrol.target, Some(origin)))
          orderUpdates += (rawId -> stamped)
          stamped

      scanEnemyForMove(rawId, base) match
        case Some((_, enemyBase)) =>
          engageOrChase(rawId, base, enemyBase)
        case None =>
          val toTargetDistSq: Fixed = base.transform.position.distanceSquaredTo(patrol.target)
          if toTargetDistSq <= ArrivalThresholdSq then
            if origin.distanceSquaredTo(patrol.target) > ArrivalThresholdSq then
              val reversed: UnitOrder.Patrol = UnitOrder.Patrol(origin, Some(patrol.target))
              orderUpdates += (rawId -> workingQueue.replaceHead(reversed))
            clearVelocity(rawId)
          else
            moveToward(rawId, base, patrol.target, toTargetDistSq)
    end stepPatrol

    private def scanEnemyForMove(rawId: Int, base: EntityBase): Option[(EntityId, EntityBase)] =
      base.spec.weapon match
        case Some(weapon) =>
          val found: Option[(EntityId, EntityBase)] =
            CombatPhase.findNearestEnemy(base, weapon.acquisitionRange, state)
          val enemyRawId: Int = found match
            case Some((enemyId, _)) => enemyId.value
            case None               => AcquiredTargets.NoTarget
          acquiredAttackers += rawId
          acquiredEnemyIds += enemyRawId
          found
        case None =>
          None
    end scanEnemyForMove

    private def engageOrChase(rawId: Int, base: EntityBase, enemyBase: EntityBase): Unit =
      val weaponRange: Fixed =
        base.spec.weapon.map(_.range).getOrElse(Fixed.Zero) +
          base.transform.radius + enemyBase.transform.radius
      val distSq: Fixed = base.transform.position.distanceSquaredTo(enemyBase.transform.position)
      if distSq <= weaponRange.squared then
        clearVelocity(rawId)
      else
        moveToward(rawId, base, enemyBase.transform.position, distSq)
    end engageOrChase

    private def stepToWaypoint(rawId: Int, base: EntityBase, target: Vec2, queue: OrderQueue): Unit =
      val toTargetDistSq: Fixed = base.transform.position.distanceSquaredTo(target)
      if toTargetDistSq <= ArrivalThresholdSq then
        orderUpdates += (rawId -> queue.pop)
        velocityUpdates += (rawId -> Vec2.Zero)
      else
        moveToward(rawId, base, target, toTargetDistSq)
    end stepToWaypoint

    private def moveToward(rawId: Int, base: EntityBase, target: Vec2, toTargetDistSq: Fixed): Unit =
      val maxStep: Fixed = base.spec.moveSpeed / TicksPerSecondFixed
      val sepForce: Vec2 = computeSeparation(rawId, base, base.spec.layer, state)
      val desiredDir: Vec2 =
        computeMoveDirection(base.transform.position, target, base.spec.layer, rules.map, flowFields)
      val dir: Vec2 =
        if sepForce.isZero then desiredDir
        else
          val combined: Vec2 = desiredDir + (sepForce * SeparationWeight)
          if combined.isZero then Vec2.Zero else combined.normalized
      val stepVec: Vec2 =
        if dir.isZero then Vec2.Zero
        else
          val stepLen: Fixed =
            if toTargetDistSq >= maxStep.squared then maxStep
            else toTargetDistSq.sqrt
          dir * stepLen
      applyStep(rawId, base, stepVec)
    end moveToward

    private def idleSeparate(rawId: Int, base: EntityBase): Unit =
      val sepForce: Vec2 = computeSeparation(rawId, base, base.spec.layer, state)
      if sepForce.isZero then
        clearVelocity(rawId)
      else
        val maxStep: Fixed = base.spec.moveSpeed / TicksPerSecondFixed
        val idleStep: Vec2 = (sepForce * (maxStep * IdleSeparationScale)).clampLength(maxStep)
        applyStep(rawId, base, idleStep)
    end idleSeparate

    private def applyStep(rawId: Int, base: EntityBase, stepVec: Vec2): Unit =
      val movedPos: Vec2 =
        resolveMove(
          base.transform.position,
          stepVec,
          base.transform.radius,
          base.spec.layer,
          rules.map,
          state.dynamicBlocked,
        )
      val actualVel: Vec2 = movedPos - base.transform.position
      if !actualVel.isZero then
        transformUpdates += (rawId -> base.transform.copy(position = movedPos))
        velocityUpdates += (rawId -> actualVel)
      else
        clearVelocity(rawId)
    end applyStep

    private def clearVelocity(rawId: Int): Unit =
      if state.velocities.get(rawId).exists(!_.isZero) then
        velocityUpdates += (rawId -> Vec2.Zero)
    end clearVelocity

  end ShardRunner

  /** Merges ordered shard results into a single deterministic `WorldDelta.BatchUpdateMovement`. */
  def mergeShards(shards: Vector[MovementShardResult]): Vector[WorldDelta] =
    val (transforms, velocities, orders) =
      if shards.size == SingleShard then
        val single: MovementShardResult = shards.head
        (single.transforms, single.velocities, single.orders)
      else
        val tBuilder = Vector.newBuilder[(Int, Transform)]
        val vBuilder = Vector.newBuilder[(Int, Vec2)]
        val oBuilder = Vector.newBuilder[(Int, OrderQueue)]
        shards.foreach: shard =>
          tBuilder ++= shard.transforms
          vBuilder ++= shard.velocities
          oBuilder ++= shard.orders
        (tBuilder.result(), vBuilder.result(), oBuilder.result())

    if transforms.isEmpty && velocities.isEmpty && orders.isEmpty then Vector.empty
    else Vector(WorldDelta.BatchUpdateMovement(transforms, velocities, orders))
  end mergeShards

  /** Merges ordered shard `AttackMove` target scans into a single deterministic lookup table. */
  def mergeAcquiredTargets(shards: Vector[MovementShardResult]): AcquiredTargets =
    if shards.size == SingleShard then shards.head.acquiredTargets
    else AcquiredTargets.merge(shards.map(_.acquiredTargets))
  end mergeAcquiredTargets

  /** Sequential entry point returning deltas, events, and pre-acquired `AttackMove` targets for `CombatPhase`. */
  def runWithTargets(state: GameState, rules: GameRules): (Vector[WorldDelta], Vector[GameEvent], AcquiredTargets) =
    val goals: Vector[TileCoord] = collectGoals(state, rules)
    val (flowFields, updatedCacheOpt) = resolveFlowFieldsSequential(goals, state, rules)
    val allIds: Vector[Int] = state.entities.keysIterator.toVector
    val result: MovementShardResult = runShard(allIds, state, rules, flowFields)
    val moveDeltas: Vector[WorldDelta] = mergeShards(Vector(result))
    val allDeltas: Vector[WorldDelta] = updatedCacheOpt match
      case Some(cache) => moveDeltas :+ WorldDelta.SetFlowFieldCache(cache)
      case None        => moveDeltas
    (allDeltas, Vector.empty, result.acquiredTargets)
  end runWithTargets

  /** Sequential entry point used by standalone callers and tests. */
  def run(state: GameState, rules: GameRules): (Vector[WorldDelta], Vector[GameEvent]) =
    val (deltas, events, _) = runWithTargets(state, rules)
    (deltas, events)
  end run

  private def computeMoveDirection(
    pos: Vec2,
    target: Vec2,
    layer: MovementLayer,
    map: StaticMap,
    flowFields: Map[TileCoord, FlowField],
  ): Vec2 =
    (layer.tag: @switch) match
      case MovementLayer.TagAir =>
        (target - pos).normalized
      case MovementLayer.TagGround =>
        val currentTile: TileCoord = map.worldToTile(pos)
        val goalTile: TileCoord = map.worldToTile(target)
        if currentTile == goalTile then (target - pos).normalized
        else
          flowFields.get(goalTile) match
            case Some(field) =>
              field.nextTileFrom(currentTile) match
                case Some(nextTile) => (map.tileCenter(nextTile) - pos).normalized
                case None           => (target - pos).normalized
            case None =>
              (target - pos).normalized
      case other =>
        throw IllegalStateException(s"Unhandled MovementLayer tag: $other")
  end computeMoveDirection

  private def computeSeparation(
    selfId: Int,
    selfBase: EntityBase,
    selfLayer: MovementLayer,
    state: GameState,
  ): Vec2 =
    val selfPos: Vec2 = selfBase.transform.position
    val selfRadius: Fixed = selfBase.transform.radius
    val queryRadius: Fixed = selfRadius + SeparationMargin

    var forceX: Fixed = Fixed.Zero
    var forceY: Fixed = Fixed.Zero

    state.spatialGrid.foreachInRadius(selfPos, queryRadius, state.entities): (otherId, otherBase, distSq) =>
      if otherId != selfId then
        val minDist: Fixed = selfRadius + otherBase.transform.radius
        if distSq < minDist.squared then
          val sameLayer: Boolean = !otherBase.spec.isResource && otherBase.spec.layer == selfLayer
          if sameLayer then
            val diffX: Fixed = selfPos.x - otherBase.transform.position.x
            val diffY: Fixed = selfPos.y - otherBase.transform.position.y
            val dist: Fixed = distSq.sqrt
            val overlapRatio: Fixed = (minDist - dist) / minDist
            if diffX.isZero && diffY.isZero then
              val pushDir: Vec2 = deterministicOverlapNudge(selfId, otherId)
              forceX = forceX + (pushDir.x * overlapRatio)
              forceY = forceY + (pushDir.y * overlapRatio)
            else if !dist.isZero then
              forceX = forceX + ((diffX / dist) * overlapRatio)
              forceY = forceY + ((diffY / dist) * overlapRatio)

    Vec2(forceX, forceY)
  end computeSeparation

  /** Deterministic tie-breaker when two units occupy the exact same coordinate (no RNG contention). */
  private def deterministicOverlapNudge(selfId: Int, otherId: Int): Vec2 =
    val baseX: Fixed = if selfId < otherId then -OverlapNudgeUnit.x else OverlapNudgeUnit.x
    val dx: Fixed = if (selfId & ParityBitX) == ZeroInt then baseX else -baseX
    val dy: Fixed = if (selfId & ParityBitY) == ZeroInt then OverlapNudgeUnit.y else -OverlapNudgeUnit.y
    Vec2(dx, dy)
  end deterministicOverlapNudge

  private def resolveMove(
    origin: Vec2,
    delta: Vec2,
    radius: Fixed,
    layer: MovementLayer,
    map: StaticMap,
    dynamicBlocked: BitSet,
  ): Vec2 =
    val fullTarget: Vec2 = map.clampToBounds(origin + delta, radius)
    (layer.tag: @switch) match
      case MovementLayer.TagAir =>
        fullTarget
      case MovementLayer.TagGround =>
        if canOccupy(fullTarget, radius, map, dynamicBlocked) then fullTarget
        else
          val slideX: Vec2 = map.clampToBounds(Vec2(origin.x + delta.x, origin.y), radius)
          if !delta.x.isZero && canOccupy(slideX, radius, map, dynamicBlocked) then slideX
          else
            val slideY: Vec2 = map.clampToBounds(Vec2(origin.x, origin.y + delta.y), radius)
            if !delta.y.isZero && canOccupy(slideY, radius, map, dynamicBlocked) then slideY
            else if !canOccupy(origin, radius, map, dynamicBlocked) then
              val targetTile: TileCoord = map.worldToTile(fullTarget)
              val isTargetPassable: Boolean =
                map.isWalkable(targetTile.x, targetTile.y) &&
                  !dynamicBlocked.contains(map.indexOf(targetTile.x, targetTile.y))
              if isTargetPassable then
                fullTarget
              else origin
            else origin
      case other =>
        throw IllegalStateException(s"Unhandled MovementLayer tag: $other")
  end resolveMove

  private[sim] def canOccupy(
    pos: Vec2,
    radius: Fixed,
    map: StaticMap,
    dynamicBlocked: BitSet,
  ): Boolean =
    val minTx: Int = (pos.x - radius).floorInt
    val maxTx: Int = (pos.x + radius).floorInt
    val minTy: Int = (pos.y - radius).floorInt
    val maxTy: Int = (pos.y + radius).floorInt

    var ty: Int = minTy
    var passable: Boolean = true
    while ty <= maxTy && passable do
      var tx: Int = minTx
      while tx <= maxTx && passable do
        passable = map.isWalkable(tx, ty) && !dynamicBlocked.contains(map.indexOf(tx, ty))
        tx += 1
      ty += 1
    passable
  end canOccupy

end MovementPhase
