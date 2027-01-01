package bluesky.core.sim

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.*
import bluesky.core.util.{ IntPairs, SortedVector }
import bluesky.core.util.IntMapOps.*
import bluesky.core.world.{ FlowField, FlowFieldCache, Footprint, StaticMap, VisionGrid }
import scala.annotation.switch
import scala.collection.immutable.{ BitSet, IntMap }
import scala.collection.mutable

final case class MovementShardResult(
  transforms: IntPairs[Transform],
  velocities: IntPairs[Vec2],
  orders: IntPairs[OrderQueue],
  // Workers that gave up on a building site. Unlike `orders`, `Reducer` refunds the buildings dropped here.
  abandonedSites: Vector[WorldDelta.SetOrderQueue],
  events: Vector[GameEvent],
  acquiredTargets: AcquiredTargets,
)

/** How the ground units of one player get around: the tiles their player believes to be blocked, those held by
  * units that hold their position, and the flow fields around both by packed goal tile index.
  */
final case class PlayerRoutes(blocked: BitSet, held: BitSet, fields: IntMap[FlowField]):
  val avoided: BitSet = if held.isEmpty then blocked else blocked | held

  def fieldFor(goalTile: TileCoord, map: StaticMap): Option[FlowField] =
    fields.get(map.indexOf(goalTile.x, goalTile.y))
  end fieldFor
end PlayerRoutes

/** Where units want to go, and the building that covers this tile as far as their player knows. */
final case class RouteGoal(tile: TileCoord, building: Option[Footprint])

/** Whose routes these are. `direct` routes take no notice of units that hold their position, and `raw` is the player's
  * id. While any unit holds its position, there are also routes `around` those. Wide units (`radius > 0.5`) get their
  * own, as they do not fit through every gap that small ones fit through.
  */
opaque type RouteKey = Int

object RouteKey:
  def direct(player: PlayerId): RouteKey = player.value
  def around(player: PlayerId, isWide: Boolean): RouteKey = -1 - (player.value * 2 + (if isWide then 1 else 0))
  def fromRaw(raw: Int): RouteKey = raw

  extension (key: RouteKey)
    def raw: Int = key
    def isDirect: Boolean = key >= 0
    def isWide: Boolean = key < 0 && (-1 - key) % 2 == 1
    def player: PlayerId = PlayerId(if key < 0 then (-1 - key) / 2 else key)
end RouteKey

/** What it takes to get one player's routes: `cache` holds the flow fields computed so far, `misses` are the goals
  * without a valid one. `goals` must be in-bounds tiles sorted in `(y, x)` order (as produced by
  * `MovementPhase.collectGoals`) so their packed tile indices are ascending.
  */
final case class RoutePlan(
  key: RouteKey,
  goals: Vector[TileCoord],
  cache: FlowFieldCache,
  misses: Vector[RouteGoal],
)

/** A flow field to compute. All requests with the same key share the `passable` mask and `held` tiles. */
final case class FlowFieldRequest(key: RouteKey, goal: RouteGoal, passable: IArray[Boolean], held: BitSet)

/** Pure, shardable movement, flow-field steering, and local boids separation phase.
  *
  * Units find their way by what their player knows (`PlayerKnowledge`), and are stopped by what is really there.
  *
  * Exposes `collectGoals`, `runShard`, and `mergeShards` so `engine` can execute flow-field
  * generation and entity steering across all CPU cores via Cats Effect `Parallel` (`parTraverse`)
  * while producing bit-identical results to sequential execution.
  */
object MovementPhase:
  private inline val ArrivalThresholdNum = 1L
  private inline val ArrivalThresholdDen = 4L
  private inline val SeparationWeightNum = 3L
  private inline val SeparationWeightDen = 2L
  private inline val IdleSeparationScaleNum = 1L
  private inline val IdleSeparationScaleDen = 2L
  private inline val WorkSpeedScaleNum = 1L
  private inline val WorkSpeedScaleDen = 3L
  private inline val SeparationMarginNum = 1L
  private inline val SeparationMarginDen = 8L
  private inline val ClearanceMarginNum = 1L
  private inline val ClearanceMarginDen = 16L
  private inline val CrampedSlackScaleNum = 1L
  private inline val CrampedSlackScaleDen = 2L
  private inline val MakeWayPush = 6
  private inline val MakeWaySidestep = 2
  // For how long units push against others that hold their position before they give up (half a second)
  private inline val MaxBlockedTicks = 10
  private inline val BlockedProgressNum = 1L
  private inline val BlockedProgressDen = 2L
  private inline val ParityBitY = 2

  private val ArrivalThreshold: Fixed = Fixed.fromRatio(ArrivalThresholdNum, ArrivalThresholdDen)
  private val ArrivalThresholdSq: Fixed = ArrivalThreshold.squared
  private val SeparationWeight: Fixed = Fixed.fromRatio(SeparationWeightNum, SeparationWeightDen)
  private val IdleSeparationScale: Fixed = Fixed.fromRatio(IdleSeparationScaleNum, IdleSeparationScaleDen)
  private val WorkSpeedScale: Fixed = Fixed.fromRatio(WorkSpeedScaleNum, WorkSpeedScaleDen)
  private val SeparationMargin: Fixed = Fixed.fromRatio(SeparationMarginNum, SeparationMarginDen)
  private val ClearanceMargin: Fixed = Fixed.fromRatio(ClearanceMarginNum, ClearanceMarginDen)
  private val MakeWayWeight: Fixed = Fixed.fromInt(MakeWayPush)
  private val MakeWaySideWeight: Fixed = Fixed.fromInt(MakeWaySidestep)
  private val BlockedProgress: Fixed = Fixed.fromRatio(BlockedProgressNum, BlockedProgressDen)
  private val CrampedSlackScale: Fixed = Fixed.fromRatio(CrampedSlackScaleNum, CrampedSlackScaleDen)
  private val OverlapNudgeSouthEast: Vec2 = Vec2(Fixed.One, Fixed.Half).normalized
  private val OverlapNudgeNorthEast: Vec2 = Vec2(OverlapNudgeSouthEast.x, -OverlapNudgeSouthEast.y)
  private val OverlapNudgeNorthWest: Vec2 = -OverlapNudgeSouthEast
  private val OverlapNudgeSouthWest: Vec2 = -OverlapNudgeNorthEast
  private val NegUnitX: Vec2 = -Vec2.UnitX
  private val NegUnitY: Vec2 = -Vec2.UnitY

  /** Collects the distinct destination tiles of each player's moving ground units, by raw `RouteKey` and in
    * deterministic `(y, x)` order.
    */
  def collectGoals(state: GameState, standing: StandingUnits, rules: GameRules): IntMap[Vector[TileCoord]] =
    val map: StaticMap = rules.map
    val mapWidth: Int = map.width
    val goals: mutable.HashMap[Int, mutable.ArrayBuilder.ofInt] = mutable.HashMap.empty

    def addGoal(routeKeyRaw: Int, tileKey: Int): Unit =
      val buf: mutable.ArrayBuilder.ofInt = goals.getOrElseUpdate(routeKeyRaw, new mutable.ArrayBuilder.ofInt)
      buf += tileKey
    end addGoal

    state.orders.foreachEntry: (rawId, queue) =>
      if !queue.isEmpty then
        val base: EntityBase | Null = state.entities.getOrNull(rawId)
        if (base ne null) && base.spec.moveSpeed.isPositive && base.spec.layer == MovementLayer.Ground then
          val order: UnitOrder = queue.orders.head
          val target: Vec2 | Null = (order.tag: @switch) match
            case UnitOrder.MoveToTag     => order.asInstanceOf[UnitOrder.MoveTo].target
            case UnitOrder.AttackMoveTag => order.asInstanceOf[UnitOrder.AttackMove].target
            case UnitOrder.PatrolTag     => order.asInstanceOf[UnitOrder.Patrol].target
            case UnitOrder.AttackTag     =>
              val targetId: EntityId = order.asInstanceOf[UnitOrder.Attack].targetId
              val targetBase: EntityBase | Null = state.entities.getOrNull(targetId.value)
              if targetBase eq null then null
              else
                val vision: VisionGrid | Null = state.fogOfWar.getOrNull(base.owner.value)
                if (vision eq null) || vision.isPositionVisible(targetBase.transform.position) then
                  targetBase.transform.position
                else null
            case UnitOrder.BuildTag | UnitOrder.ConstructTag =>
              // A worker that has arrived walks along the walls without a flow field.
              ConstructionPhase.siteOf(order, state, rules) match
                case Some(site) if !ConstructionPhase.isInReach(base, site) => site.center
                case _                                                      => null
            case _ => null
          if target ne null then
            val tile: TileCoord = map.worldToTile(target)
            val tileKey: Int = map.indexOf(tile.x, tile.y)
            addGoal(RouteKey.direct(base.owner).raw, tileKey)
            if standing.anyHolding && !isHarvesting(rawId, base, state) then
              addGoal(keyAround(base).raw, tileKey)

    var result: IntMap[Vector[TileCoord]] = IntMap.empty
    goals.foreachEntry: (rawKey, buf) =>
      val arr: Array[Int] = buf.result()
      if arr.nonEmpty then
        java.util.Arrays.sort(arr)
        val tileBuilder = Vector.newBuilder[TileCoord]
        var prev: Int = -1
        var i: Int = 0
        while i < arr.length do
          val k: Int = arr(i)
          if k != prev then
            tileBuilder += TileCoord(k % mapWidth, k / mapWidth)
            prev = k
          i += 1
        result = result.updated(rawKey, tileBuilder.result())
    result
  end collectGoals

  /** The key of the routes that lead `base` around units that hold their position. */
  private def keyAround(base: EntityBase): RouteKey =
    RouteKey.around(base.owner, isWide = base.transform.radius > Fixed.Half)
  end keyAround

  /** Like in SC2, harvesting workers pass through units that hold their position, so they take the direct way. */
  private def isHarvesting(rawId: Int, base: EntityBase, state: GameState): Boolean =
    base.spec.isWorker && state.harvesters.hasKey(rawId)
  end isHarvesting

  /** Looks up each player's goals among the cached flow fields that avoid exactly the tiles the player knows of, and
    * lead to the building that the player knows of at the goal. Each player's `goals` must be in-bounds tiles sorted
    * in `(y, x)` order (as returned by `collectGoals`).
    *
    * There is no plan for routes around holding units if the player knows of none. The direct ones are the same then.
    */
  def planRoutes(
    goals: IntMap[Vector[TileCoord]],
    state: GameState,
    standing: StandingUnits,
    rules: GameRules,
  ): Vector[RoutePlan] =
    val map: StaticMap = rules.map
    val blockedTiles: Map[PlayerId, BitSet] =
      goals.keysIterator
        .map(RouteKey.fromRaw(_).player)
        .toSet
        .map(player => player -> PlayerKnowledge.blockedTiles(state, map, player))
        .toMap
    goals.iterator
      .map: (rawKey, playerGoals) =>
        val key: RouteKey = RouteKey.fromRaw(rawKey)
        val held: BitSet =
          if key.isDirect then BitSet.empty
          else PlayerKnowledge.heldTiles(state, standing, map, key.player, key.isWide)
        (key, held, playerGoals)
      .filter((key, held, _) => key.isDirect || held.nonEmpty)
      .map: (key, held, playerGoals) =>
        val player: PlayerId = key.player
        val blocked: BitSet = blockedTiles(player)
        val cache: FlowFieldCache =
          state.flowFieldCaches
            .getOrElse(key.raw, FlowFieldCache.Empty)
            .forTiles(blocked, held)
        val covered: Vector[TileCoord] = playerGoals.filter(goal => blocked.contains(map.indexOf(goal.x, goal.y)))
        val footprints: Map[TileCoord, Footprint] = PlayerKnowledge.footprintsAt(state, player, covered)
        val misses: Vector[RouteGoal] =
          playerGoals
            .map(tile => RouteGoal(tile, footprints.get(tile)))
            .filterNot: goal =>
              cache.get(map.indexOf(goal.tile.x, goal.tile.y)).exists(_.building == goal.building)
        RoutePlan(key, playerGoals, cache, misses)
      .toVector
  end planRoutes

  /** The flow fields that `plans` are missing. They are independent, so they can be computed in parallel. */
  def flowFieldRequests(plans: Vector[RoutePlan], rules: GameRules): Vector[FlowFieldRequest] =
    plans
      .filter(_.misses.nonEmpty)
      .flatMap: plan =>
        val passable: IArray[Boolean] = FlowField.buildPassabilityMask(rules.map, plan.cache.blocked)
        plan.misses.map(goal => FlowFieldRequest(plan.key, goal, passable, plan.cache.held))
  end flowFieldRequests

  def computeFlowField(request: FlowFieldRequest, rules: GameRules): (Int, FlowField) =
    val goal: RouteGoal = request.goal
    request.key.raw ->
      FlowField.computeWithMask(rules.map, request.passable, request.held, goal.tile, goal.building)
  end computeFlowField

  /** Combines cached and newly `computed` flow fields into routes, with the updated caches if there are any changes.
    * Each plan's `goals` must be in-bounds tiles sorted in `(y, x)` order so their packed tile indices are ascending.
    *
    * Caches for routes around holding units are dropped as soon as nobody uses them, as these units may never return.
    */
  def finishRoutes(
    plans: Vector[RoutePlan],
    computed: Vector[(Int, FlowField)],
    state: GameState,
    rules: GameRules,
  ): (IntMap[PlayerRoutes], Option[IntMap[FlowFieldCache]]) =
    val map: StaticMap = rules.map
    val computedByPlayer: Map[Int, Vector[FlowField]] = computed.groupMap(_._1)(_._2)
    val caches: Vector[(Int, FlowFieldCache)] = plans.map: plan =>
      val added: Vector[FlowField] = computedByPlayer.getOrElse(plan.key.raw, Vector.empty)
      val cache: FlowFieldCache =
        if added.isEmpty then plan.cache
        else
          val goalKeys: SortedVector[Int] =
            SortedVector.fromSorted(plan.goals.map(goal => map.indexOf(goal.x, goal.y)))
          plan.cache.putAll(state.tick.value, added, goalKeys, map)
      plan.key.raw -> cache
    val routes: Vector[(Int, PlayerRoutes)] =
      plans
        .zip(caches)
        .map: (plan, entry) =>
          val cache: FlowFieldCache = entry._2
          val fields: IntMap[FlowField] =
            if cache.fields.size == plan.goals.size then cache.fields
            else
              var active: IntMap[FlowField] = IntMap.empty
              plan.goals.foreach: goal =>
                val key: Int = map.indexOf(goal.x, goal.y)
                val field: FlowField | Null = cache.fields.getOrNull(key)
                if field ne null then active = active.updated(key, field)
              active
          plan.key.raw -> PlayerRoutes(cache.blocked, cache.held, fields)
    val used: IntMap[PlayerRoutes] = IntMap.from(routes)
    val kept: IntMap[FlowFieldCache] =
      state.flowFieldCaches.filter((rawKey, _) => RouteKey.fromRaw(rawKey).isDirect || used.hasKey(rawKey))
    val hasChanged: Boolean = computed.nonEmpty || kept.size < state.flowFieldCaches.size
    (used, Option.when(hasChanged)(kept ++ caches))
  end finishRoutes

  /** Computes the routes of all players on the calling thread, reusing valid cache entries. Each player's `goals` must
    * be in-bounds tiles sorted in `(y, x)` order (as returned by `collectGoals`).
    */
  def resolveRoutesSequential(
    goals: IntMap[Vector[TileCoord]],
    state: GameState,
    standing: StandingUnits,
    rules: GameRules,
  ): (IntMap[PlayerRoutes], Option[IntMap[FlowFieldCache]]) =
    val plans: Vector[RoutePlan] = planRoutes(goals, state, standing, rules)
    finishRoutes(plans, flowFieldRequests(plans, rules).map(computeFlowField(_, rules)), state, rules)
  end resolveRoutesSequential

  /** Runs movement and local separation for a deterministic shard of entities. */
  def runShard(
    shard: EntityShard,
    state: GameState,
    standing: StandingUnits,
    rules: GameRules,
    routes: IntMap[PlayerRoutes],
  ): MovementShardResult =
    val runner: ShardRunner = ShardRunner(state, standing, rules, routes)
    shard.foreach((rawId, base) => runner.stepEntity(rawId, base))
    runner.result()
  end runShard

  private final class ShardRunner(
    state: GameState,
    standing: StandingUnits,
    rules: GameRules,
    routes: IntMap[PlayerRoutes],
  ):
    private val transformUpdates: IntPairs.Builder[Transform] = IntPairs.newBuilder[Transform]
    private val velocityUpdates: IntPairs.Builder[Vec2] = IntPairs.newBuilder[Vec2]
    private val orderUpdates: IntPairs.Builder[OrderQueue] = IntPairs.newBuilder[OrderQueue]
    private val abandonedSites: mutable.Builder[WorldDelta.SetOrderQueue, Vector[WorldDelta.SetOrderQueue]] =
      Vector.newBuilder[WorldDelta.SetOrderQueue]
    private val events: mutable.Builder[GameEvent, Vector[GameEvent]] = Vector.newBuilder[GameEvent]
    private val acquiredAttackers: mutable.ArrayBuilder.ofInt = new mutable.ArrayBuilder.ofInt
    private val acquiredEnemyIds: mutable.ArrayBuilder.ofInt = new mutable.ArrayBuilder.ofInt
    private val parkedCrowds: ParkedCrowds = ParkedCrowds(state, standing, includesHolding = true)
    private lazy val stoppedCrowds: ParkedCrowds = ParkedCrowds(state, standing, includesHolding = false)
    private val holdingUnits: HoldingUnits = HoldingUnits(state, standing)

    def stepEntity(rawId: Int, base: EntityBase): Unit =
      if base.spec.moveSpeed.isPositive then
        val queue: OrderQueue = state.orders.getOrElse(rawId, OrderQueue.Empty)
        queue.current match
          case None =>
            idleSeparate(rawId, base)
          case Some(order) =>
            (order.tag: @switch) match
              case UnitOrder.HoldPositionTag =>
                clearVelocity(rawId)

              case UnitOrder.MoveToTag =>
                stepToWaypoint(rawId, base, order.asInstanceOf[UnitOrder.MoveTo].target, queue)

              case UnitOrder.AttackMoveTag =>
                val target: Vec2 = order.asInstanceOf[UnitOrder.AttackMove].target
                scanEnemyForMove(rawId, base) match
                  case Some((_, enemyBase)) => engageOrChase(rawId, base, enemyBase)
                  case None                 => stepToWaypoint(rawId, base, target, queue)

              case UnitOrder.PatrolTag =>
                stepPatrol(rawId, base, order.asInstanceOf[UnitOrder.Patrol], queue)

              case UnitOrder.AttackTag =>
                val targetId: EntityId = order.asInstanceOf[UnitOrder.Attack].targetId
                val visionOpt: Option[VisionGrid] = state.fogOfWar.get(base.owner.value)
                state.entityOf(targetId) match
                  case Some(targetBase)
                      if state.vitals.get(targetId.value).exists(_.isAlive) &&
                        visionOpt.forall(_.isPositionVisible(targetBase.transform.position)) =>
                    engageOrChase(rawId, base, targetBase)
                  case _ =>
                    orderUpdates.add(rawId, queue.pop)
                    clearVelocity(rawId)

              case UnitOrder.BuildTag | UnitOrder.ConstructTag =>
                ConstructionPhase.siteOf(order, state, rules) match
                  case Some(site) if ConstructionPhase.isInReach(base, site) =>
                    workAlongWalls(rawId, base, site)
                  case Some(site) =>
                    siteWaypoint(rawId, base, site) match
                      case Some(target) =>
                        moveToward(rawId, base, target, base.transform.position.distanceSquaredTo(target))
                      case None =>
                        abandonedSites += WorldDelta.SetOrderQueue(EntityId(rawId), queue.pop)
                        events += ConstructionPhase.noWayEvent(base.owner, order, site, state, rules)
                        clearVelocity(rawId)
                  case None =>
                    idleSeparate(rawId, base)

              case _ =>
                idleSeparate(rawId, base)
    end stepEntity

    /** The routes of a unit around those that can stop it, as far as its player knows of any. */
    private def routesOf(rawId: Int, base: EntityBase): Option[PlayerRoutes] =
      aroundRoutesOf(rawId, base).orElse(directRoutesOf(base))
    end routesOf

    private def aroundRoutesOf(rawId: Int, base: EntityBase): Option[PlayerRoutes] =
      if isStoppable(rawId, base) then routes.get(keyAround(base).raw) else None
    end aroundRoutesOf

    private def directRoutesOf(base: EntityBase): Option[PlayerRoutes] =
      routes.get(RouteKey.direct(base.owner).raw)
    end directRoutesOf

    /** The way of a unit to `target` around those that can stop it, if its player knows of any. */
    private def wayAround(rawId: Int, base: EntityBase, target: Vec2): Option[FlowField] =
      aroundRoutesOf(rawId, base).flatMap(_.fieldFor(rules.map.worldToTile(target), rules.map))
    end wayAround

    /** Whether units that hold their position have to make room before a unit can go on. */
    private def hasNoWayOn(base: EntityBase, field: FlowField): Boolean =
      val tile: TileCoord = rules.map.worldToTile(base.transform.position)
      field.isCutOff(tile) || field.isAtHeldTile(tile)
    end hasNoWayOn

    /** Whether units that hold their position can stop this one. They never stop aircraft and harvesting workers. */
    private def isStoppable(rawId: Int, base: EntityBase): Boolean =
      standing.anyHolding && base.spec.layer == MovementLayer.Ground && !isHarvesting(rawId, base, state)
    end isStoppable

    def result(): MovementShardResult =
      MovementShardResult(
        transforms = transformUpdates.result(),
        velocities = velocityUpdates.result(),
        orders = orderUpdates.result(),
        abandonedSites = abandonedSites.result(),
        events = events.result(),
        acquiredTargets = AcquiredTargets.fromSortedArrays(acquiredAttackers.result(), acquiredEnemyIds.result()),
      )
    end result

    private def stepPatrol(rawId: Int, base: EntityBase, patrol: UnitOrder.Patrol, queue: OrderQueue): Unit =
      val origin: Vec2 = patrol.returnPoint.getOrElse(base.transform.position)
      val workingQueue: OrderQueue =
        if patrol.returnPoint.isDefined then queue
        else
          val stamped: OrderQueue = queue.replaceHead(UnitOrder.Patrol(patrol.target, Some(origin)))
          orderUpdates.add(rawId, stamped)
          stamped

      scanEnemyForMove(rawId, base) match
        case Some((_, enemyBase)) =>
          engageOrChase(rawId, base, enemyBase)
        case None =>
          val toTargetDistSq: Fixed = base.transform.position.distanceSquaredTo(patrol.target)
          if hasArrived(rawId, base, patrol.target, toTargetDistSq) then
            if origin.distanceSquaredTo(patrol.target) > ArrivalThresholdSq then
              val reversed: UnitOrder.Patrol = UnitOrder.Patrol(origin, Some(patrol.target))
              orderUpdates.add(rawId, workingQueue.replaceHead(reversed))
            clearVelocity(rawId)
          else if hasGivenUp(rawId, base, patrol.target, toTargetDistSq, workingQueue) then
            orderUpdates.add(rawId, workingQueue.replaceHead(UnitOrder.Patrol(origin, Some(patrol.target))))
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
      val weaponRange: Fixed = base.spec.attackReach + enemyBase.transform.radius
      val distSq: Fixed = base.transform.position.distanceSquaredTo(enemyBase.transform.position)
      if distSq <= weaponRange.squared then
        clearVelocity(rawId)
      else
        moveToward(rawId, base, enemyBase.transform.position, distSq)
    end engageOrChase

    private def stepToWaypoint(rawId: Int, base: EntityBase, target: Vec2, queue: OrderQueue): Unit =
      val toTargetDistSq: Fixed = base.transform.position.distanceSquaredTo(target)
      if hasArrived(rawId, base, target, toTargetDistSq) ||
        hasGivenUp(rawId, base, target, toTargetDistSq, queue)
      then
        orderUpdates.add(rawId, queue.pop)
        // Not `clearVelocity`: a unit that gives up may just have got a velocity from its last step.
        velocityUpdates.add(rawId, Vec2.Zero)
    end stepToWaypoint

    /** Moves a unit toward `target`. True when units that hold their position have kept it from getting any closer for
      * some time.
      */
    private def hasGivenUp(
      rawId: Int,
      base: EntityBase,
      target: Vec2,
      toTargetDistSq: Fixed,
      queue: OrderQueue,
    ): Boolean =
      if isBehindStoppedUnits(rawId, base, target) then
        // One that comes to a halt here stops for good. One that was sent off from here stands for a moment, so that
        // its player sees that it got the order.
        val vel: Vec2 | Null = state.velocities.getOrNull(rawId)
        val wasMoving: Boolean = (vel ne null) && !vel.isZero
        clearVelocity(rawId)
        wasMoving || !hasTimeLeft(rawId, queue)
      else
        val isHeldUp: Boolean = moveToward(rawId, base, target, toTargetDistSq)
        if isHeldUp then !hasTimeLeft(rawId, queue)
        else
          if queue.blockedTicks > 0 then orderUpdates.add(rawId, queue.copy(blockedTicks = 0))
          false
    end hasGivenUp

    /** Counts one more blocked tick, unless it is the last one. */
    private def hasTimeLeft(rawId: Int, queue: OrderQueue): Boolean =
      val blockedTicks: Int = queue.blockedTicks + 1
      val isTimeLeft: Boolean = blockedTicks < MaxBlockedTicks
      if isTimeLeft then orderUpdates.add(rawId, queue.copy(blockedTicks = blockedTicks))
      isTimeLeft
    end hasTimeLeft

    /** Whether a unit touches a crowd that has already stopped in front of the units that hold their position, and is
      * closer to `target`. These units may keep it from `target`, or stand on `target` themselves.
      */
    private def isBehindStoppedUnits(rawId: Int, base: EntityBase, target: Vec2): Boolean =
      standing.anyParked && isStoppable(rawId, base) &&
        wayAround(rawId, base, target).exists: around =>
          val tile: TileCoord = rules.map.worldToTile(base.transform.position)
          val isCutOff: Boolean = around.isCutOff(tile)
          (isCutOff || around.isGoalHeld) &&
          directRoutesOf(base)
            .flatMap(_.fieldFor(around.goal, rules.map))
            .exists: direct =>
              val distance: Int = direct.distanceAt(tile)
              stoppedCrowds.hasJoined(rawId, base, target, Fixed.Zero): member =>
                val memberTile: TileCoord = rules.map.worldToTile(member.transform.position)
                // A unit with a way must not stop for those that stand next to other holding units on its way.
                (isCutOff || around.isAtHeldTile(memberTile)) && direct.distanceAt(memberTile) < distance &&
                holdingUnits.isNextTo(member)
    end isBehindStoppedUnits

    /** True when a unit is at `target`, or as close to it as it gets: the target may be in a wall or water, too close
      * to a wall for a unit of this size, or taken by a crowd of the player's own units or by another one sent there.
      */
    private def hasArrived(rawId: Int, base: EntityBase, target: Vec2, toTargetDistSq: Fixed): Boolean =
      if toTargetDistSq <= ArrivalThresholdSq then true
      else
        val goalTile: TileCoord = rules.map.worldToTile(target)
        val isGround: Boolean = base.spec.layer == MovementLayer.Ground
        // `EconomyPhase` decides when a harvesting worker has arrived.
        val isAtWork: Boolean = isHarvesting(rawId, base, state)
        if isGround && !rules.map.isWalkable(goalTile) then
          routesOf(rawId, base)
            .flatMap(_.fieldFor(goalTile, rules.map))
            .exists: field =>
              val tile: TileCoord = rules.map.worldToTile(base.transform.position)
              field.distanceAt(tile) == 0 ||
              !isAtWork && field.isReachable(tile) &&
              parkedCrowds.hasJoined(rawId, base, target, field.tilesToGoal(tile).squared): member =>
                field.distanceAt(rules.map.worldToTile(member.transform.position)) == 0
        else if isAtWork then false
        else
          val radius: Fixed = base.transform.radius
          // Without room at the target, units end up next to it. In the corner of two walls that is sqrt(2) * radius.
          val maxSlack: Fixed = radius * CrampedSlackScale
          val isNear: Boolean = toTargetDistSq <= (radius + maxSlack).squared
          // Most units are still far away from a target that nobody is at. This is cheaper than looking for room there.
          (isNear || parkedCrowds.isCovered(base.owner, base.spec.layer, target, maxSlack)) && {
            val slack: Fixed = if fitsAt(rawId, base, target) then Fixed.Zero else maxSlack
            (isNear && !slack.isZero) ||
            isSharingTarget(rawId, base, target, toTargetDistSq) ||
            parkedCrowds.isCovered(base.owner, base.spec.layer, target, slack) &&
            parkedCrowds.hasJoined(rawId, base, target, toTargetDistSq): member =>
              member.transform.position.distanceSquaredTo(target) <= (member.transform.radius + slack).squared
          }
    end hasArrived

    /** Whether a unit stands on `target`, and touches another one of its player that was sent there as well and is in
      * its way. Neither lets the other one get any closer, so they would push each other to and fro forever.
      */
    private def isSharingTarget(rawId: Int, base: EntityBase, target: Vec2, toTargetDistSq: Fixed): Boolean =
      val pos: Vec2 = base.transform.position
      val radius: Fixed = base.transform.radius
      var isSharing: Boolean = false
      if toTargetDistSq <= radius.squared then
        state.nearby.foreachInRadius(pos, radius): (otherId, other, _) =>
          if !isSharing && otherId != rawId && other.owner == base.owner && other.spec.layer == base.spec.layer &&
            (other.transform.position - pos).dot(target - pos).isPositive && isSentTo(otherId, target)
          then isSharing = true
      isSharing
    end isSharingTarget

    private def isSentTo(rawId: Int, target: Vec2): Boolean =
      val queue: OrderQueue | Null = state.orders.getOrNull(rawId)
      if (queue eq null) || queue.isEmpty then false
      else
        val order: UnitOrder = queue.orders.head
        (order.tag: @switch) match
          case UnitOrder.MoveToTag     => order.asInstanceOf[UnitOrder.MoveTo].target == target
          case UnitOrder.AttackMoveTag => order.asInstanceOf[UnitOrder.AttackMove].target == target
          case UnitOrder.PatrolTag     => order.asInstanceOf[UnitOrder.Patrol].target == target
          case _                       => false
    end isSentTo

    /** Whether a unit has room at `target`, as far as its player knows. */
    private def fitsAt(rawId: Int, base: EntityBase, target: Vec2): Boolean =
      val radius: Fixed = base.transform.radius
      rules.map.clampToBounds(target, radius) == target &&
      (base.spec.layer != MovementLayer.Ground ||
        canOccupy(target, radius, rules.map, routesOf(rawId, base).fold(BitSet.empty)(_.blocked)) &&
        !holdingUnits.isTaken(base, target))
    end fitsAt

    /** Takes a step toward `target`. True if it brings the unit hardly any closer because of units that hold their
      * position. A unit without a way around those walks up to them.
      */
    private def moveToward(rawId: Int, base: EntityBase, target: Vec2, toTargetDistSq: Fixed): Boolean =
      val spec: UnitSpec = base.spec
      val pos: Vec2 = base.transform.position
      val currentTile: TileCoord = rules.map.worldToTile(pos)
      val hasWay: Boolean = !wayAround(rawId, base, target).exists(hasNoWayOn(base, _))
      val isInsideBuilding: Boolean =
        spec.layer == MovementLayer.Ground &&
          state.dynamicBlocked.contains(rules.map.indexOf(currentTile.x, currentTile.y))
      val sepForce: Vec2 = separationOf(rawId, base, isParked = false, ignoreBuildings = isInsideBuilding)
      val desiredDir: Vec2 =
        if isInsideBuilding then
          nearestBuildingExit(pos, currentTile, rules.map, state.dynamicBlocked).getOrElse((target - pos).normalized)
        else
          computeMoveDirection(
            pos,
            currentTile,
            target,
            base.transform.radius,
            spec.layer,
            rules.map,
            if hasWay then routesOf(rawId, base) else directRoutesOf(base),
          )
      val dir: Vec2 =
        if sepForce.isZero then desiredDir
        else (desiredDir + (sepForce * SeparationWeight)).normalized
      val stepLen: Fixed =
        if toTargetDistSq >= spec.maxStepPerTickSq then spec.maxStepPerTick
        else toTargetDistSq.sqrt
      val gotCloser: Boolean =
        applyStep(rawId, base, dir * stepLen, hasWay).dot(desiredDir) >= stepLen * BlockedProgress
      // Others may also hold up a unit that has a way. Then it does not matter who holds their position beside it.
      !gotCloser && isStoppable(rawId, base) &&
      (if hasWay then holdingUnits.isInWay(base, desiredDir * stepLen) else holdingUnits.isNextTo(base))
    end moveToward

    private def separationOf(rawId: Int, base: EntityBase, isParked: Boolean, ignoreBuildings: Boolean): Vec2 =
      val passesHolding: Boolean = standing.anyHolding && isHarvesting(rawId, base, state)
      computeSeparation(rawId, base, isParked, state, standing, ignoreBuildings, passesHolding)
    end separationOf

    /** Where a worker heads on its way to a site: the site itself, unless the flow field ends here, for example because
      * it leads to another side of a walled-in site, or because the worker stands inside a building. It then heads for
      * the nearest side of the site it can get to. `None` when its player knows of no way to any side.
      */
    private def siteWaypoint(rawId: Int, base: EntityBase, site: ConstructionPhase.Site): Option[Vec2] =
      val pos: Vec2 = base.transform.position
      val tile: TileCoord = rules.map.worldToTile(pos)
      val goalTile: TileCoord = rules.map.worldToTile(site.center)
      val hasRoute: Boolean =
        tile == goalTile || routesOf(rawId, base)
          .flatMap(_.fieldFor(goalTile, rules.map))
          .exists(_.nextTileFrom(tile).isDefined)
      if hasRoute then Some(site.center)
      else
        PlayerKnowledge
          .nearestSideTile(state, rules.map, base.owner, pos, site)
          .map: side =>
            PlayerKnowledge
              .nextTileTo(state, rules.map, base.owner, pos, side)
              .fold(site.center)(rules.map.tileCenter)
    end siteWaypoint

    /** Walks slowly around the building, without making way for others. */
    private def workAlongWalls(rawId: Int, base: EntityBase, site: ConstructionPhase.Site): Unit =
      val pos: Vec2 = base.transform.position
      val toTarget: Vec2 = ConstructionPhase.workTarget(pos, base.transform.radius, site, state.tick) - pos
      applyStep(rawId, base, toTarget.clampLength(base.spec.maxStepPerTick * WorkSpeedScale), hasWay = true)
    end workAlongWalls

    private def idleSeparate(rawId: Int, base: EntityBase): Unit =
      val spec: UnitSpec = base.spec
      val sepForce: Vec2 = separationOf(rawId, base, standing.parked.contains(rawId), ignoreBuildings = false)
      if sepForce.isZero then
        clearVelocity(rawId)
      else
        val maxStep: Fixed = spec.maxStepPerTick
        val idleStep: Vec2 = (sepForce * (maxStep * IdleSeparationScale)).clampLength(maxStep)
        applyStep(rawId, base, idleStep, hasWay = false)
    end idleSeparate

    /** Moves a unit by `stepVec`, or as far as it gets. Returns the actual step. `hasWay` tells whether there is a way
      * past the units that hold their position.
      */
    private def applyStep(rawId: Int, base: EntityBase, stepVec: Vec2, hasWay: Boolean): Vec2 =
      val movedPos: Vec2 =
        if isStoppable(rawId, base) then holdingUnits.stepAround(base, stepVec, hasWay)(positionAfter(base, _))
        else positionAfter(base, stepVec)
      val actualVel: Vec2 = movedPos - base.transform.position
      if !actualVel.isZero then
        transformUpdates.add(rawId, base.transform.copy(position = movedPos))
        velocityUpdates.add(rawId, actualVel)
      else clearVelocity(rawId)
      actualVel
    end applyStep

    /** Where a step leads to, given the walls and buildings. */
    private def positionAfter(base: EntityBase, step: Vec2): Vec2 =
      val transform: Transform = base.transform
      resolveMove(transform.position, step, transform.radius, base.spec.layer, rules.map, state.dynamicBlocked)
    end positionAfter

    private def clearVelocity(rawId: Int): Unit =
      val vel: Vec2 | Null = state.velocities.getOrNull(rawId)
      if (vel ne null) && !vel.isZero then
        velocityUpdates.add(rawId, Vec2.Zero)
    end clearVelocity

  end ShardRunner

  /** Merges ordered shard results into a single deterministic `WorldDelta.BatchUpdateMovement`, followed by the workers
    * that gave up on a building site.
    */
  def mergeShards(shards: Vector[MovementShardResult]): Vector[WorldDelta] =
    val (transforms, velocities, orders) =
      if shards.size == 1 then
        val single: MovementShardResult = shards.head
        (single.transforms, single.velocities, single.orders)
      else
        (
          IntPairs.concat(shards.map(_.transforms)),
          IntPairs.concat(shards.map(_.velocities)),
          IntPairs.concat(shards.map(_.orders)),
        )

    val abandonedSites: Vector[WorldDelta] = shards.flatMap(_.abandonedSites)
    if transforms.isEmpty && velocities.isEmpty && orders.isEmpty then abandonedSites
    else WorldDelta.BatchUpdateMovement(transforms, velocities, orders) +: abandonedSites
  end mergeShards

  /** Merges ordered shard `AttackMove` target scans into a single deterministic lookup table. */
  def mergeAcquiredTargets(shards: Vector[MovementShardResult]): AcquiredTargets =
    if shards.size == 1 then shards.head.acquiredTargets
    else AcquiredTargets.merge(shards.map(_.acquiredTargets))
  end mergeAcquiredTargets

  /** Sequential entry point returning deltas, events, and pre-acquired `AttackMove` targets for `CombatPhase`. */
  def runWithTargets(state: GameState, rules: GameRules): (Vector[WorldDelta], Vector[GameEvent], AcquiredTargets) =
    val standing: StandingUnits = StandingUnits.of(state)
    val goals: IntMap[Vector[TileCoord]] = collectGoals(state, standing, rules)
    val (routes, updatedCachesOpt) = resolveRoutesSequential(goals, state, standing, rules)
    val runner: ShardRunner = ShardRunner(state, standing, rules, routes)
    state.entities.foreachEntry(runner.stepEntity)
    val result: MovementShardResult = runner.result()
    val moveDeltas: Vector[WorldDelta] = mergeShards(Vector(result))
    val allDeltas: Vector[WorldDelta] = moveDeltas ++ updatedCachesOpt.map(WorldDelta.SetFlowFieldCaches(_))
    (allDeltas, result.events, result.acquiredTargets)
  end runWithTargets

  /** Sequential entry point used by standalone callers and tests. */
  def run(state: GameState, rules: GameRules): (Vector[WorldDelta], Vector[GameEvent]) =
    val (deltas, events, _) = runWithTargets(state, rules)
    (deltas, events)
  end run

  private def computeMoveDirection(
    pos: Vec2,
    currentTile: TileCoord,
    target: Vec2,
    radius: Fixed,
    layer: MovementLayer,
    map: StaticMap,
    routes: Option[PlayerRoutes],
  ): Vec2 =
    (layer.tag: @switch) match
      case MovementLayer.AirTag =>
        (target - pos).normalized
      case MovementLayer.GroundTag =>
        val goalTile: TileCoord = map.worldToTile(target)
        if currentTile == goalTile then (target - pos).normalized
        else
          val waypoint: Option[Vec2] =
            for
              known <- routes
              field <- known.fieldFor(goalTile, map)
              nextTile <- field.nextTileFrom(currentTile)
            yield adjustedTileCenter(nextTile, radius, map, known.avoided)
          (waypoint.getOrElse(target) - pos).normalized
      case other =>
        throw IllegalStateException(s"Unhandled MovementLayer tag: $other")
  end computeMoveDirection

  /** Cardinal unit direction toward the nearest open tile outside the building(s) covering `tile`, or `None` if all
    * four cardinal directions hit static walls or map borders before an open tile.
    */
  private def nearestBuildingExit(
    pos: Vec2,
    tile: TileCoord,
    map: StaticMap,
    dynamicBlocked: BitSet,
  ): Option[Vec2] =
    val distWest: Fixed = exitDistance(pos.x, tile.x, tile.y, -1, 0, map, dynamicBlocked)
    val distEast: Fixed = exitDistance(pos.x, tile.x, tile.y, 1, 0, map, dynamicBlocked)
    val distNorth: Fixed = exitDistance(pos.y, tile.x, tile.y, 0, -1, map, dynamicBlocked)
    val distSouth: Fixed = exitDistance(pos.y, tile.x, tile.y, 0, 1, map, dynamicBlocked)

    var bestDist: Fixed = Fixed.MaxValue
    var bestDir: Vec2 = Vec2.Zero
    if distWest < bestDist then
      bestDist = distWest
      bestDir = NegUnitX
    if distEast < bestDist then
      bestDist = distEast
      bestDir = Vec2.UnitX
    if distNorth < bestDist then
      bestDist = distNorth
      bestDir = NegUnitY
    if distSouth < bestDist then
      bestDist = distSouth
      bestDir = Vec2.UnitY
    if bestDir.isZero then None else Some(bestDir)
  end nearestBuildingExit

  private def exitDistance(
    coord: Fixed,
    startX: Int,
    startY: Int,
    dx: Int,
    dy: Int,
    map: StaticMap,
    dynamicBlocked: BitSet,
  ): Fixed =
    var tx: Int = startX + dx
    var ty: Int = startY + dy
    while map.isWalkable(tx, ty) && dynamicBlocked.contains(map.indexOf(tx, ty)) do
      tx += dx
      ty += dy
    if !map.isWalkable(tx, ty) then Fixed.MaxValue
    else if dx < 0 then coord - Fixed.fromInt(tx + 1)
    else if dx > 0 then Fixed.fromInt(tx) - coord
    else if dy < 0 then coord - Fixed.fromInt(ty + 1)
    else Fixed.fromInt(ty) - coord
  end exitDistance

  /** Shifts a flow-field tile center away from adjacent walls/buildings for wide units (`radius > 0.5`).
    *
    * Assumes `radius <= UnitSpec.MaxGroundUnitRadius` (enforced by `GameRules`). For `radius > 15/16` the shift
    * exceeds half a tile, so the waypoint can land in an unchecked diagonal neighbor.
    */
  private def adjustedTileCenter(
    tile: TileCoord,
    radius: Fixed,
    map: StaticMap,
    dynamicBlocked: BitSet,
  ): Vec2 =
    val base: Vec2 = map.tileCenter(tile)
    if radius <= Fixed.Half then base
    else
      val extra: Fixed = radius - Fixed.Half + ClearanceMargin
      val blockedW: Boolean = isTileBlocked(tile.x - 1, tile.y, map, dynamicBlocked)
      val blockedE: Boolean = isTileBlocked(tile.x + 1, tile.y, map, dynamicBlocked)
      val blockedN: Boolean = isTileBlocked(tile.x, tile.y - 1, map, dynamicBlocked)
      val blockedS: Boolean = isTileBlocked(tile.x, tile.y + 1, map, dynamicBlocked)
      val shiftX: Fixed =
        if blockedW && !blockedE then extra
        else if blockedE && !blockedW then -extra
        else Fixed.Zero
      val shiftY: Fixed =
        if blockedN && !blockedS then extra
        else if blockedS && !blockedN then -extra
        else Fixed.Zero
      if shiftX.isZero && shiftY.isZero then base
      else Vec2(base.x + shiftX, base.y + shiftY)
  end adjustedTileCenter

  /** Sum of the pushes away from all units and buildings that overlap this unit.
    *
    * A unit on its way ignores the parked units of its own player, which make way for it instead. If both pushed each
    * other, the pushes of a crowd would turn it to and fro at every step.
    *
    * With `passesHolding` it also ignores all units that hold their position. As these never give way, a line of them
    * could otherwise push it back forever.
    */
  private def computeSeparation(
    selfId: Int,
    selfBase: EntityBase,
    isSelfParked: Boolean,
    state: GameState,
    standing: StandingUnits,
    ignoreBuildings: Boolean,
    passesHolding: Boolean,
  ): Vec2 =
    val selfLayer: MovementLayer = selfBase.spec.layer
    val selfPos: Vec2 = selfBase.transform.position
    val selfRadius: Fixed = selfBase.transform.radius
    val queryRadius: Fixed = selfRadius + SeparationMargin

    var forceX: Fixed = Fixed.Zero
    var forceY: Fixed = Fixed.Zero

    state.nearby.foreachInRadius(selfPos, queryRadius): (otherId, otherBase, distSq) =>
      if otherId != selfId then
        val minDist: Fixed = selfRadius + otherBase.transform.radius
        if distSq < minDist.squared then
          val sameLayer: Boolean =
            !otherBase.spec.isResource &&
              !(ignoreBuildings && otherBase.spec.isBuilding) &&
              !(passesHolding && standing.holding.contains(otherId)) &&
              otherBase.spec.layer == selfLayer
          val isOneParked: Boolean =
            sameLayer && standing.parked.contains(otherId) != isSelfParked && otherBase.owner == selfBase.owner &&
              otherBase.spec.moveSpeed.isPositive
          if sameLayer && (!isOneParked || isSelfParked) then
            if distSq.isZero then
              // Also true for units up to 255 raw units apart on each axis, whose squared distance rounds to 0.
              val pushDir: Vec2 = deterministicOverlapNudge(selfId, otherId)
              forceX = forceX + pushDir.x
              forceY = forceY + pushDir.y
            else
              val diffX: Fixed = selfPos.x - otherBase.transform.position.x
              val diffY: Fixed = selfPos.y - otherBase.transform.position.y
              val dist: Fixed = distSq.sqrt
              val overlapRatio: Fixed = (minDist - dist) / minDist
              if isOneParked then
                val push: Vec2 = makeWayPush(Vec2(diffX / dist, diffY / dist), otherId, state)
                forceX = forceX + (push.x * overlapRatio)
                forceY = forceY + (push.y * overlapRatio)
              else
                forceX = forceX + ((diffX / dist) * overlapRatio)
                forceY = forceY + ((diffY / dist) * overlapRatio)

    Vec2(forceX, forceY)
  end computeSeparation

  private def makeWayPush(away: Vec2, otherId: Int, state: GameState): Vec2 =
    makeWayDirection(away, state.velocities.getOrElse(otherId, Vec2.Zero).normalized) * MakeWayWeight
  end makeWayPush

  /** Which way a parked unit steps to make way for one that is headed along `course`. `away` leads straight away from
    * that unit. In front of it this would mean running ahead of it, so the parked unit mostly steps to the side.
    */
  private def makeWayDirection(away: Vec2, course: Vec2): Vec2 =
    val ahead: Fixed = away.dot(course)
    if !ahead.isPositive then away
    else
      val aside: Vec2 = (away - (course * ahead)).normalized
      val side: Vec2 = if aside.isZero then Vec2(-course.y, course.x) else aside
      (away + (side * MakeWaySideWeight)).normalized
  end makeWayDirection

  /** Which way to push a unit away from another one that is on the same spot, or too close to tell the direction.
    *
    * The two units of a pair always get opposite directions. Otherwise they would move on together.
    */
  private def deterministicOverlapNudge(selfId: Int, otherId: Int): Vec2 =
    val isSameParity: Boolean = ((selfId ^ otherId) & ParityBitY) == 0
    if selfId < otherId then if isSameParity then OverlapNudgeNorthWest else OverlapNudgeSouthWest
    else if isSameParity then OverlapNudgeSouthEast
    else OverlapNudgeNorthEast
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
      case MovementLayer.AirTag =>
        fullTarget
      case MovementLayer.GroundTag =>
        if canOccupy(fullTarget, radius, map, dynamicBlocked) then fullTarget
        else
          val slideX: Vec2 = map.clampToBounds(Vec2(origin.x + delta.x, origin.y), radius)
          if !delta.x.isZero && canOccupy(slideX, radius, map, dynamicBlocked) then slideX
          else
            val slideY: Vec2 = map.clampToBounds(Vec2(origin.x, origin.y + delta.y), radius)
            if !delta.y.isZero && canOccupy(slideY, radius, map, dynamicBlocked) then slideY
            else if !canOccupy(origin, radius, map, dynamicBlocked) then
              // A unit standing where a building was placed is inside it, and may walk through it to get out.
              val originTile: TileCoord = map.worldToTile(origin)
              val targetTile: TileCoord = map.worldToTile(fullTarget)
              val isInsideBuilding: Boolean = dynamicBlocked.contains(map.indexOf(originTile.x, originTile.y))
              val canStepOut: Boolean =
                if isInsideBuilding then map.isWalkable(targetTile.x, targetTile.y)
                else !isTileBlocked(targetTile.x, targetTile.y, map, dynamicBlocked)
              if canStepOut then fullTarget else origin
            else
              wallSlide(origin, fullTarget, delta, radius, map, dynamicBlocked)
      case other =>
        throw IllegalStateException(s"Unhandled MovementLayer tag: $other")
  end resolveMove

  /** Slides a blocked unit along the wall/building tile it hits most deeply (e.g., around a ramp corner).
    *
    * Picks the blocked tile penetrated deepest at `blockedTarget`, takes the contact normal from that tile's closest
    * point to `origin`, and removes the normal component from `delta`. The slide runs parallel to the tile's
    * supporting line, so it can never penetrate that tile, and `slide.dot(delta) == slide.lengthSquared >= 0`, so it
    * never moves against the desired direction (units pressed into concave corners settle instead of jittering).
    */
  private def wallSlide(
    origin: Vec2,
    blockedTarget: Vec2,
    delta: Vec2,
    radius: Fixed,
    map: StaticMap,
    dynamicBlocked: BitSet,
  ): Vec2 =
    val minTx: Int = (blockedTarget.x - radius).floorInt
    val maxTx: Int = (blockedTarget.x + radius).floorInt
    val minTy: Int = (blockedTarget.y - radius).floorInt
    val maxTy: Int = (blockedTarget.y + radius).floorInt

    var found: Boolean = false
    var bestTx: Int = minTx
    var bestTy: Int = minTy
    var bestDistSq: Fixed = radius.squared
    var ty: Int = minTy
    while ty <= maxTy do
      var tx: Int = minTx
      while tx <= maxTx do
        if isTileBlocked(tx, ty, map, dynamicBlocked) then
          val dx: Fixed = blockedTarget.x - blockedTarget.x.clamp(Fixed.fromInt(tx), Fixed.fromInt(tx + 1))
          val dy: Fixed = blockedTarget.y - blockedTarget.y.clamp(Fixed.fromInt(ty), Fixed.fromInt(ty + 1))
          val distSq: Fixed = dx.squared + dy.squared
          if distSq < bestDistSq then
            found = true
            bestTx = tx
            bestTy = ty
            bestDistSq = distSq
        tx += 1
      ty += 1

    if !found then origin
    else
      val closest: Vec2 = Vec2(
        origin.x.clamp(Fixed.fromInt(bestTx), Fixed.fromInt(bestTx + 1)),
        origin.y.clamp(Fixed.fromInt(bestTy), Fixed.fromInt(bestTy + 1)),
      )
      val normal: Vec2 = (origin - closest).normalized
      val slide: Vec2 = delta - (normal * delta.dot(normal))
      if slide.isZero then origin
      else
        val candidate: Vec2 = map.clampToBounds(origin + slide, radius)
        if canOccupy(candidate, radius, map, dynamicBlocked) then candidate else origin
  end wallSlide

  private def isTileBlocked(
    tx: Int,
    ty: Int,
    map: StaticMap,
    dynamicBlocked: BitSet,
  ): Boolean =
    !map.isWalkable(tx, ty) || dynamicBlocked.contains(map.indexOf(tx, ty))
  end isTileBlocked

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
    val radiusSq: Fixed = radius.squared

    var ty: Int = minTy
    var passable: Boolean = true
    while ty <= maxTy && passable do
      var tx: Int = minTx
      while tx <= maxTx && passable do
        if isTileBlocked(tx, ty, map, dynamicBlocked) then
          val closestX: Fixed = pos.x.clamp(Fixed.fromInt(tx), Fixed.fromInt(tx + 1))
          val closestY: Fixed = pos.y.clamp(Fixed.fromInt(ty), Fixed.fromInt(ty + 1))
          val dx: Fixed = pos.x - closestX
          val dy: Fixed = pos.y - closestY
          if (dx.squared + dy.squared) < radiusSq then passable = false
        tx += 1
      ty += 1
    passable
  end canOccupy

end MovementPhase
