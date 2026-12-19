package bluesky.core.sim

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.*
import bluesky.core.world.{ FlowField, FlowFieldCache, StaticMap }
import scala.annotation.switch
import scala.collection.immutable.BitSet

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
            state.entityOf(order.asInstanceOf[UnitOrder.Attack].targetId).map(_.transform.position)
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
    val transformUpdates = Vector.newBuilder[(Int, Transform)]
    val velocityUpdates = Vector.newBuilder[(Int, Vec2)]
    val orderUpdates = Vector.newBuilder[(Int, OrderQueue)]
    val acquiredAttackers = new scala.collection.mutable.ArrayBuilder.ofInt
    val acquiredEnemyIds = new scala.collection.mutable.ArrayBuilder.ofInt

    entityIds.foreach: rawId =>
      state.entities.get(rawId) match
        case Some(base) if base.spec.moveSpeed.isPositive =>
          val spec: UnitSpec = base.spec
          val maxStep: Fixed = spec.moveSpeed / TicksPerSecondFixed
          val queue: OrderQueue = state.orders.getOrElse(rawId, OrderQueue.Empty)
          val activeTag: Int = queue.current.map(_.tag).getOrElse(UnitOrder.TagStop)

          if activeTag == UnitOrder.TagHoldPosition then
            if state.velocities.get(rawId).exists(!_.isZero) then
              velocityUpdates += (rawId -> Vec2.Zero)
          else
            val sepForce: Vec2 = computeSeparation(rawId, base, spec.layer, state)
            (activeTag: @switch) match
              case UnitOrder.TagMoveTo =>
                val target: Vec2 = queue.current.get.asInstanceOf[UnitOrder.MoveTo].target
                stepToward(
                  rawId,
                  base,
                  spec,
                  target,
                  queue,
                  popOnArrival = true,
                  maxStep,
                  sepForce,
                  state,
                  rules,
                  flowFields,
                  transformUpdates,
                  velocityUpdates,
                  orderUpdates,
                )

              case UnitOrder.TagAttackMove =>
                val target: Vec2 = queue.current.get.asInstanceOf[UnitOrder.AttackMove].target
                val engagedEnemy: Option[(EntityId, EntityBase)] =
                  scanEnemyForMove(rawId, base, spec, state, acquiredAttackers, acquiredEnemyIds)
                engagedEnemy match
                  case Some((_, enemyBase)) =>
                    engageEnemyOrChase(
                      rawId,
                      base,
                      spec,
                      enemyBase,
                      queue,
                      maxStep,
                      sepForce,
                      state,
                      rules,
                      flowFields,
                      transformUpdates,
                      velocityUpdates,
                      orderUpdates,
                    )
                  case None =>
                    stepToward(
                      rawId,
                      base,
                      spec,
                      target,
                      queue,
                      popOnArrival = true,
                      maxStep,
                      sepForce,
                      state,
                      rules,
                      flowFields,
                      transformUpdates,
                      velocityUpdates,
                      orderUpdates,
                    )

              case UnitOrder.TagPatrol =>
                val patrol: UnitOrder.Patrol = queue.current.get.asInstanceOf[UnitOrder.Patrol]
                val origin: Vec2 = patrol.returnPoint.getOrElse(base.transform.position)
                val workingQueue: OrderQueue =
                  if patrol.returnPoint.isDefined then queue
                  else queue.replaceHead(UnitOrder.Patrol(patrol.target, Some(origin)))
                if patrol.returnPoint.isEmpty then
                  orderUpdates += (rawId -> workingQueue)

                val engagedEnemy: Option[(EntityId, EntityBase)] =
                  scanEnemyForMove(rawId, base, spec, state, acquiredAttackers, acquiredEnemyIds)
                engagedEnemy match
                  case Some((_, enemyBase)) =>
                    engageEnemyOrChase(
                      rawId,
                      base,
                      spec,
                      enemyBase,
                      workingQueue,
                      maxStep,
                      sepForce,
                      state,
                      rules,
                      flowFields,
                      transformUpdates,
                      velocityUpdates,
                      orderUpdates,
                    )
                  case None =>
                    val toTargetDistSq: Fixed = (patrol.target - base.transform.position).lengthSquared
                    if toTargetDistSq <= ArrivalThresholdSq then
                      if origin.distanceSquaredTo(patrol.target) > ArrivalThresholdSq then
                        val reversed: UnitOrder.Patrol = UnitOrder.Patrol(origin, Some(patrol.target))
                        orderUpdates += (rawId -> workingQueue.replaceHead(reversed))
                      if state.velocities.get(rawId).exists(!_.isZero) then
                        velocityUpdates += (rawId -> Vec2.Zero)
                    else
                      stepToward(
                        rawId,
                        base,
                        spec,
                        patrol.target,
                        workingQueue,
                        popOnArrival = false,
                        maxStep,
                        sepForce,
                        state,
                        rules,
                        flowFields,
                        transformUpdates,
                        velocityUpdates,
                        orderUpdates,
                      )

              case UnitOrder.TagAttack =>
                val targetId: EntityId = queue.current.get.asInstanceOf[UnitOrder.Attack].targetId
                state.entityOf(targetId) match
                  case Some(targetBase) if state.vitals.get(targetId.value).exists(_.isAlive) =>
                    engageEnemyOrChase(
                      rawId,
                      base,
                      spec,
                      targetBase,
                      queue,
                      maxStep,
                      sepForce,
                      state,
                      rules,
                      flowFields,
                      transformUpdates,
                      velocityUpdates,
                      orderUpdates,
                    )
                  case _ =>
                    orderUpdates += (rawId -> queue.pop)
                    if state.velocities.get(rawId).exists(!_.isZero) then
                      velocityUpdates += (rawId -> Vec2.Zero)

              case _ =>
                if !sepForce.isZero then
                  val idleStep: Vec2 = (sepForce * (maxStep * IdleSeparationScale)).clampLength(maxStep)
                  val movedPos: Vec2 =
                    resolveMove(
                      base.transform.position,
                      idleStep,
                      base.transform.radius,
                      spec.layer,
                      rules.map,
                      state.dynamicBlocked,
                    )
                  val actualVel: Vec2 = movedPos - base.transform.position
                  if !actualVel.isZero then
                    transformUpdates += (rawId -> base.transform.copy(position = movedPos))
                    velocityUpdates += (rawId -> actualVel)
                  else if state.velocities.get(rawId).exists(!_.isZero) then
                    velocityUpdates += (rawId -> Vec2.Zero)
                else if state.velocities.get(rawId).exists(!_.isZero) then
                  velocityUpdates += (rawId -> Vec2.Zero)
        case _ => ()

    MovementShardResult(
      transforms = transformUpdates.result(),
      velocities = velocityUpdates.result(),
      orders = orderUpdates.result(),
      acquiredTargets = AcquiredTargets.fromSortedArrays(acquiredAttackers.result(), acquiredEnemyIds.result()),
    )
  end runShard

  private def scanEnemyForMove(
    rawId: Int,
    base: EntityBase,
    spec: UnitSpec,
    state: GameState,
    acquiredAttackers: scala.collection.mutable.ArrayBuilder.ofInt,
    acquiredEnemyIds: scala.collection.mutable.ArrayBuilder.ofInt,
  ): Option[(EntityId, EntityBase)] =
    spec.weapon match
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

  private def engageEnemyOrChase(
    rawId: Int,
    base: EntityBase,
    spec: UnitSpec,
    enemyBase: EntityBase,
    queue: OrderQueue,
    maxStep: Fixed,
    sepForce: Vec2,
    state: GameState,
    rules: GameRules,
    flowFields: Map[TileCoord, FlowField],
    transformUpdates: scala.collection.mutable.Builder[(Int, Transform), Vector[(Int, Transform)]],
    velocityUpdates: scala.collection.mutable.Builder[(Int, Vec2), Vector[(Int, Vec2)]],
    orderUpdates: scala.collection.mutable.Builder[(Int, OrderQueue), Vector[(Int, OrderQueue)]],
  ): Unit =
    val weaponRange: Fixed =
      spec.weapon.map(_.range).getOrElse(Fixed.Zero) +
        base.transform.radius + enemyBase.transform.radius
    if base.transform.position.distanceSquaredTo(enemyBase.transform.position) <= weaponRange.squared then
      if state.velocities.get(rawId).exists(!_.isZero) then
        velocityUpdates += (rawId -> Vec2.Zero)
    else
      stepToward(
        rawId,
        base,
        spec,
        enemyBase.transform.position,
        queue,
        popOnArrival = false,
        maxStep,
        sepForce,
        state,
        rules,
        flowFields,
        transformUpdates,
        velocityUpdates,
        orderUpdates,
      )
  end engageEnemyOrChase

  private def stepToward(
    rawId: Int,
    base: EntityBase,
    spec: UnitSpec,
    target: Vec2,
    queue: OrderQueue,
    popOnArrival: Boolean,
    maxStep: Fixed,
    sepForce: Vec2,
    state: GameState,
    rules: GameRules,
    flowFields: Map[TileCoord, FlowField],
    transformUpdates: scala.collection.mutable.Builder[(Int, Transform), Vector[(Int, Transform)]],
    velocityUpdates: scala.collection.mutable.Builder[(Int, Vec2), Vector[(Int, Vec2)]],
    orderUpdates: scala.collection.mutable.Builder[(Int, OrderQueue), Vector[(Int, OrderQueue)]],
  ): Unit =
    val toTarget: Vec2 = target - base.transform.position
    val toTargetDistSq: Fixed = toTarget.lengthSquared
    if popOnArrival && toTargetDistSq <= ArrivalThresholdSq then
      orderUpdates += (rawId -> queue.pop)
      velocityUpdates += (rawId -> Vec2.Zero)
    else
      val desiredDir: Vec2 = computeMoveDirection(base.transform.position, target, spec.layer, rules.map, flowFields)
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
      val movedPos: Vec2 =
        resolveMove(
          base.transform.position,
          stepVec,
          base.transform.radius,
          spec.layer,
          rules.map,
          state.dynamicBlocked,
        )
      val actualVel: Vec2 = movedPos - base.transform.position
      if !actualVel.isZero then
        transformUpdates += (rawId -> base.transform.copy(position = movedPos))
        velocityUpdates += (rawId -> actualVel)
      else if state.velocities.get(rawId).exists(!_.isZero) then
        velocityUpdates += (rawId -> Vec2.Zero)
  end stepToward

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
