package bluesky.core.sim

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.*
import scala.annotation.switch
import scala.collection.immutable.IntMap
import scala.collection.mutable

/** Workers putting up buildings; runs as part of `EconomyPhase`.
  *
  * A worker with a `Build` order walks to the site and starts the building when it gets there. The building was paid
  * for when the order was given, and `Reducer` refunds `Build` orders that are dropped before that. What happens next
  * depends on the building's `ConstructionStyle`.
  */
object ConstructionPhase:
  private inline val CompleteThreshold = 1
  private inline val DirectionChangeTicks = 40L
  // How often a walking worker checks that the way to its site is still open.
  private inline val RouteCheckTicks = 10L

  // Less than a tile, so a worker cannot build across a wall.
  private val ReachMargin: Fixed = Fixed.fromRatio(1L, 4L)
  // How far a builder stays from the walls, and how close it gets to a corner before it turns.
  private val WallGap: Fixed = Fixed.fromRatio(1L, 8L)

  /** The ground a building takes up, or will take up. */
  private[sim] final case class Site(anchor: TileCoord, footprint: Int):
    def center: Vec2 = Reducer.footprintCenter(anchor, footprint)
    val minX: Fixed = Fixed.fromInt(anchor.x)
    val minY: Fixed = Fixed.fromInt(anchor.y)
    val maxX: Fixed = Fixed.fromInt(anchor.x + footprint)
    val maxY: Fixed = Fixed.fromInt(anchor.y + footprint)
  end Site

  /** Where a worker with this order has to go to build, or `None` when it is not a construction order or the building
    * is no longer under construction.
    */
  private[sim] def siteOf(order: UnitOrder, state: GameState, rules: GameRules): Option[Site] =
    (order.tag: @switch) match
      case UnitOrder.BuildTag =>
        val build: UnitOrder.Build = order.asInstanceOf[UnitOrder.Build]
        rules.specOf(build.buildingKind).map(spec => Site(build.anchor, spec.footprintTiles))
      case UnitOrder.ConstructTag =>
        val buildingId: EntityId = order.asInstanceOf[UnitOrder.Construct].buildingId
        for
          construction <- state.underConstruction.get(buildingId.value)
          base <- state.entityOf(buildingId)
        yield Site(construction.anchor, base.spec.footprintTiles)
      case _ => None
  end siteOf

  /** Whether the worker is close enough to the site to work on it. */
  private[sim] def isInReach(worker: EntityBase, site: Site): Boolean =
    val pos: Vec2 = worker.transform.position
    val reach: Fixed = worker.transform.radius + ReachMargin
    (pos.x - pos.x.clamp(site.minX, site.maxX)).abs <= reach &&
    (pos.y - pos.y.clamp(site.minY, site.maxY)).abs <= reach
  end isInReach

  /** Where a builder at `pos` walks next while it works: along the walls to the next corner, changing direction from
    * time to time so that it does not get stuck behind a neighboring building.
    */
  private[sim] def workTarget(pos: Vec2, radius: Fixed, site: Site, tick: Tick): Vec2 =
    val gap: Fixed = radius + WallGap
    val left: Fixed = site.minX - gap
    val right: Fixed = site.maxX + gap
    val top: Fixed = site.minY - gap
    val bottom: Fixed = site.maxY + gap
    val isAbove: Boolean = pos.y < site.minY
    val isBelow: Boolean = pos.y > site.maxY
    val isLeft: Boolean = pos.x < site.minX
    val isRight: Boolean = pos.x > site.maxX
    val isBeforeRight: Boolean = pos.x < right - WallGap
    val isBeforeLeft: Boolean = pos.x > left + WallGap
    val isBeforeBottom: Boolean = pos.y < bottom - WallGap
    val isBeforeTop: Boolean = pos.y > top + WallGap

    if !isAbove && !isBelow && !isLeft && !isRight then nearestWayOut(pos, left, right, top, bottom)
    else if (tick.value / DirectionChangeTicks) % 2L == 0L then
      if isAbove && isBeforeRight then Vec2(right, top)
      else if isRight && isBeforeBottom then Vec2(right, bottom)
      else if isBelow && isBeforeLeft then Vec2(left, bottom)
      else Vec2(left, top)
    else if isAbove && isBeforeLeft then Vec2(left, top)
    else if isLeft && isBeforeBottom then Vec2(left, bottom)
    else if isBelow && isBeforeRight then Vec2(right, bottom)
    else Vec2(right, top)
  end workTarget

  private def nearestWayOut(pos: Vec2, left: Fixed, right: Fixed, top: Fixed, bottom: Fixed): Vec2 =
    val toSide: Vec2 = if pos.x - left <= right - pos.x then Vec2(left, pos.y) else Vec2(right, pos.y)
    val toEnd: Vec2 = if pos.y - top <= bottom - pos.y then Vec2(pos.x, top) else Vec2(pos.x, bottom)
    if (toSide.x - pos.x).abs <= (toEnd.y - pos.y).abs then toSide else toEnd
  end nearestWayOut

  private[sim] def step(
    state: GameState,
    rules: GameRules,
    deltas: mutable.Builder[WorldDelta, Vector[WorldDelta]],
    events: mutable.Builder[GameEvent, Vector[GameEvent]],
  ): Unit =
    val builders: IntMap[EntityId] = stepWorkers(state, rules, deltas, events)
    state.underConstruction.foreach: (rawId, construction) =>
      state.entities.get(rawId).foreach: building =>
        val buildingId: EntityId = EntityId(rawId)
        (building.spec.constructionStyle.tag: @switch) match
          case ConstructionStyle.BuilderStaysTag =>
            builders.get(rawId) match
              case Some(builderId) =>
                advance(buildingId, construction.copy(builderId = Some(builderId)), deltas)
                if construction.ticksRemaining <= CompleteThreshold then
                  releaseBuilder(builderId, buildingId, state, deltas)
              case None =>
                // The builder was halted or killed, so another worker may take over.
                if construction.builderId.exists(!isAssigned(_, buildingId, state)) then
                  deltas += WorldDelta.SetConstructionState(buildingId, Some(construction.copy(builderId = None)))
          case ConstructionStyle.BuilderLeavesTag =>
            advance(buildingId, construction, deltas)
          case other =>
            throw IllegalStateException(s"Unhandled ConstructionStyle tag: $other")
  end step

  /** Starts buildings whose worker has arrived. Returns the worker at work on each building, by building id: at most
    * one, and the one that is already on the job goes first.
    */
  private def stepWorkers(
    state: GameState,
    rules: GameRules,
    deltas: mutable.Builder[WorldDelta, Vector[WorldDelta]],
    events: mutable.Builder[GameEvent, Vector[GameEvent]],
  ): IntMap[EntityId] =
    var builders: IntMap[EntityId] = IntMap.empty
    state.orders.foreach: (rawId, queue) =>
      queue.current.foreach: order =>
        if order.tag == UnitOrder.BuildTag || order.tag == UnitOrder.ConstructTag then
          val workerId: EntityId = EntityId(rawId)
          val siteOpt: Option[Site] = siteOf(order, state, rules)
          val isAtSite: Boolean = siteOpt.exists(site => state.entities.get(rawId).exists(isInReach(_, site)))
          val problem: Option[GameEvent] =
            if isAtSite || (state.tick.value + rawId) % RouteCheckTicks != 0L then None
            else siteOpt.flatMap(site => state.entities.get(rawId).flatMap(routeProblem(_, order, site, state, rules)))
          if problem.isDefined then
            // `Reducer` refunds a building that was not started.
            deltas += WorldDelta.SetOrderQueue(workerId, queue.pop)
            events ++= problem
          else if order.tag == UnitOrder.BuildTag then
            if isAtSite then
              val build: UnitOrder.Build = order.asInstanceOf[UnitOrder.Build]
              val owner: PlayerId = state.entities(rawId).owner
              deltas += WorldDelta.StartBuilding(build.buildingKind, owner, build.anchor, Some(workerId))
          else
            val buildingId: EntityId = order.asInstanceOf[UnitOrder.Construct].buildingId
            if siteOpt.isEmpty || isTakenByOther(buildingId, workerId, state) then
              deltas += WorldDelta.SetOrderQueue(workerId, queue.pop)
            else if isAtSite && !builders.contains(buildingId.value) then
              builders = builders.updated(buildingId.value, workerId)
    builders
  end stepWorkers

  /** Why a walking worker has to give up: it now sees that there is no way to the site. */
  private def routeProblem(
    worker: EntityBase,
    order: UnitOrder,
    site: Site,
    state: GameState,
    rules: GameRules,
  ): Option[GameEvent] =
    val owner: PlayerId = worker.owner
    if PlayerKnowledge.canReach(state, rules.map, owner, worker.transform.position, site) then None
    else
      val isSpotTaken: Boolean = order match
        case UnitOrder.Build(kind, anchor) =>
          rules.specOf(kind).exists(!PlayerKnowledge.canPlace(state, rules.map, _, anchor, owner))
        case _ => false
      Some(
        if isSpotTaken then GameEvent.PlacementBlocked(owner, site.anchor)
        else GameEvent.SiteUnreachable(owner, site.anchor),
      )
  end routeProblem

  private def isTakenByOther(buildingId: EntityId, workerId: EntityId, state: GameState): Boolean =
    state.underConstruction
      .get(buildingId.value)
      .flatMap(_.builderId)
      .exists(builderId => builderId != workerId && isAssigned(builderId, buildingId, state))
  end isTakenByOther

  private def isAssigned(workerId: EntityId, buildingId: EntityId, state: GameState): Boolean =
    state.orders.get(workerId.value).flatMap(_.current) match
      case Some(UnitOrder.Construct(id)) => id == buildingId
      case _                             => false
  end isAssigned

  private def advance(
    buildingId: EntityId,
    construction: ConstructionState,
    deltas: mutable.Builder[WorldDelta, Vector[WorldDelta]],
  ): Unit =
    val next: Option[ConstructionState] =
      if construction.ticksRemaining <= CompleteThreshold then None
      else Some(construction.copy(ticksRemaining = construction.ticksRemaining - 1))
    deltas += WorldDelta.SetConstructionState(buildingId, next)
  end advance

  /** Sends the builder of a finished building on to its queued orders. Without any, it harvests from the building if
    * that is a refinery.
    */
  private def releaseBuilder(
    builderId: EntityId,
    buildingId: EntityId,
    state: GameState,
    deltas: mutable.Builder[WorldDelta, Vector[WorldDelta]],
  ): Unit =
    val remaining: OrderQueue = state.orders.getOrElse(builderId.value, OrderQueue.Empty).pop
    val next: OrderQueue =
      if !remaining.isEmpty then remaining
      else
        state.resources
          .collectFirst { case (rawId, node) if node.refineryId.contains(buildingId) => EntityId(rawId) }
          .fold(OrderQueue.Empty)(geyserId => OrderQueue(Vector(UnitOrder.Gather(geyserId))))
    deltas += WorldDelta.SetOrderQueue(builderId, next)
  end releaseBuilder

end ConstructionPhase
