package bluesky.core.sim

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.*
import scala.annotation.switch
import scala.collection.immutable.IntMap
import scala.collection.mutable

/** Pure economy phase: construction progress, unit production queues, and worker harvesting FSM. */
object EconomyPhase:
  private inline val TickDecrement = 1
  private inline val CompleteThreshold = 1
  private inline val CarryCapacity = 5
  private inline val HarvestDurationTicks = 20
  private inline val ZeroAmount = 0
  private inline val NoEntityId = -1
  private inline val HarvestReachMarginNum = 3L
  private inline val HarvestReachMarginDen = 4L
  private inline val SpawnOffsetMarginNum = 3L
  private inline val SpawnOffsetMarginDen = 4L
  private inline val MaxSpawnSearchRings = 4
  private inline val DefaultRallyOffsetTiles = 4
  private inline val TileStep = 1
  private inline val PatchSwitchRadiusTiles = 10

  private val HarvestReachMargin: Fixed = Fixed.fromRatio(HarvestReachMarginNum, HarvestReachMarginDen)
  private val SpawnOffsetMargin: Fixed = Fixed.fromRatio(SpawnOffsetMarginNum, SpawnOffsetMarginDen)
  private val DefaultRallyOffset: Fixed = Fixed.fromInt(DefaultRallyOffsetTiles)
  private val PatchSwitchRadiusSq: Fixed = Fixed.fromInt(PatchSwitchRadiusTiles).squared

  /** Phase-local view of which resource nodes are being extracted from and how many workers are assigned to each.
    *
    * Only one worker extracts from a node at a time. A node counts as busy for the whole tick in which its worker
    * finishes, so the outcome never depends on whether that worker is visited before or after the one waiting.
    */
  private final class NodeOccupancy(state: GameState):
    private val busy: mutable.BitSet = mutable.BitSet.empty
    // Workers per node, whatever their stage. Only counted once a worker finds its mineral patch busy.
    private var assigned: IntMap[Int] | Null = null

    state.harvesters.foreach: (_, harvester) =>
      if harvester.stage.tag == HarvestStage.GatheringTag then busy += harvester.resourceId.value

    /** Claims the node for one worker. Returns `false` when another worker is already extracting from it. */
    def tryClaim(resourceId: EntityId): Boolean = busy.add(resourceId.value)

    /** Moves one worker from `currentId` to a less crowded mineral patch nearby and returns that patch.
      *
      * Prefers the patch with the fewest assigned workers, then the nearest, then the lowest `EntityId`. A worker only
      * switches when that improves the balance, so workers never shuttle between equally crowded patches.
      */
    def switchPatch(currentId: EntityId, currentPos: Vec2): Option[(EntityId, EntityBase)] =
      val counts: IntMap[Int] = assignedCounts
      val currentCount: Int = counts.getOrElse(currentId.value, 0)
      var bestCount: Int = currentCount - 1
      var bestDistSq: Fixed = Fixed.MaxValue
      var best: Option[(EntityId, EntityBase)] = None
      state.resources.foreach: (rawId, node) =>
        val count: Int = counts.getOrElse(rawId, 0)
        val isCandidate: Boolean =
          node.kind == ResourceKind.Minerals && !node.isDepleted &&
            (count < bestCount || (count == bestCount && best.isDefined))
        if isCandidate then
          state.entities.get(rawId).foreach: base =>
            val distSq: Fixed = base.transform.position.distanceSquaredTo(currentPos)
            if distSq <= PatchSwitchRadiusSq && (count < bestCount || distSq < bestDistSq) then
              bestCount = count
              bestDistSq = distSq
              best = Some((EntityId(rawId), base))
      best.foreach: (id, _) =>
        assigned = counts.updated(currentId.value, currentCount - 1).updated(id.value, bestCount + 1)
      best
    end switchPatch

    private def assignedCounts: IntMap[Int] =
      val existing: IntMap[Int] | Null = assigned
      if existing eq null then
        state.harvesters.valuesIterator.foldLeft(IntMap.empty[Int]): (acc, harvester) =>
          acc.updateWith(harvester.resourceId.value, 1, _ + _)
      else existing
    end assignedCounts
  end NodeOccupancy

  def run(state: GameState, rules: GameRules): (Vector[WorldDelta], Vector[GameEvent]) =
    val deltas = Vector.newBuilder[WorldDelta]
    val events = Vector.newBuilder[GameEvent]

    stepConstruction(state, deltas)
    stepProduction(state, rules, deltas, events)
    stepQueuedGathers(state, deltas)
    stepHarvesters(state, deltas, events)

    (deltas.result(), events.result())
  end run

  private def stepConstruction(
    state: GameState,
    deltas: scala.collection.mutable.Builder[WorldDelta, Vector[WorldDelta]],
  ): Unit =
    state.underConstruction.foreach: (rawId, construction) =>
      val buildingId: EntityId = EntityId(rawId)
      if construction.ticksRemaining <= CompleteThreshold then
        deltas += WorldDelta.SetConstructionState(buildingId, None)
      else
        deltas += WorldDelta.SetConstructionState(
          buildingId,
          Some(construction.copy(ticksRemaining = construction.ticksRemaining - TickDecrement)),
        )
  end stepConstruction

  private def stepProduction(
    state: GameState,
    rules: GameRules,
    deltas: scala.collection.mutable.Builder[WorldDelta, Vector[WorldDelta]],
    events: scala.collection.mutable.Builder[GameEvent, Vector[GameEvent]],
  ): Unit =
    state.producers.foreach: (rawId, queue) =>
      if !state.underConstruction.contains(rawId) && !queue.isEmpty then
        state.entities.get(rawId).foreach: building =>
          val buildingId: EntityId = EntityId(rawId)
          val head: ProductionItem = queue.items.head
          if head.ticksRemaining > CompleteThreshold then
            val updatedHead: ProductionItem = head.copy(ticksRemaining = head.ticksRemaining - TickDecrement)
            deltas += WorldDelta.SetProductionQueue(buildingId, queue.copy(items = updatedHead +: queue.items.tail))
          else
            rules.specOf(head.unitKind).foreach: unitSpec =>
              val hasSupply: Boolean = state.playerOf(building.owner).exists(_.hasSupplyFor(unitSpec.supplyCost))
              if hasSupply then
                val spawnPos: Vec2 = computeSpawnPosition(building, unitSpec, queue.rallyPoint, state, rules)
                deltas += WorldDelta.SpawnEntity(head.unitKind, building.owner, spawnPos, OrderQueue(queue.rallyOrders))
                deltas += WorldDelta.SetProductionQueue(buildingId, queue.copy(items = queue.items.tail))
              else
                events += GameEvent.SupplyBlocked(building.owner)
  end stepProduction

  /** Starts harvesting for idle workers whose order queue has advanced to a `Gather` (e.g. a shift-queued
    * `MoveTo -> Gather` rally). A depleted or vanished patch just drops the `Gather` so the queue keeps advancing.
    */
  private def stepQueuedGathers(
    state: GameState,
    deltas: scala.collection.mutable.Builder[WorldDelta, Vector[WorldDelta]],
  ): Unit =
    state.orders.foreach: (rawId, queue) =>
      if !queue.isEmpty && queue.orders.head.tag == UnitOrder.GatherTag && !state.harvesters.contains(rawId) then
        state.entities.get(rawId).foreach: worker =>
          if worker.spec.isWorker then
            val workerId: EntityId = EntityId(rawId)
            val resourceId: EntityId = queue.orders.head.asInstanceOf[UnitOrder.Gather].resourceId
            (state.entityOf(resourceId), state.resources.get(resourceId.value)) match
              case (Some(resBase), Some(resNode)) if !resNode.isDepleted =>
                val harvester: HarvesterState = HarvesterState(
                  resourceId = resourceId,
                  dropoffId = None,
                  carryingKind = None,
                  carryingAmount = ZeroAmount,
                  stage = HarvestStage.MovingToResource,
                  dropoffVersion = 0,
                )
                deltas += WorldDelta.SetHarvesterState(workerId, Some(harvester))
                deltas += WorldDelta.SetOrderQueue(
                  workerId,
                  OrderQueue(Vector(UnitOrder.MoveTo(resBase.transform.position))),
                )
              case _ =>
                deltas += WorldDelta.SetOrderQueue(workerId, queue.pop)
  end stepQueuedGathers

  private def stepHarvesters(
    state: GameState,
    deltas: scala.collection.mutable.Builder[WorldDelta, Vector[WorldDelta]],
    events: scala.collection.mutable.Builder[GameEvent, Vector[GameEvent]],
  ): Unit =
    val occupancy: NodeOccupancy = NodeOccupancy(state)
    // Ascending `EntityId` order decides which worker gets a node when several arrive on the same tick.
    state.harvesters.foreach: (rawId, harvester) =>
      state.entities.get(rawId).foreach: worker =>
        val workerId: EntityId = EntityId(rawId)
        val workerPos: Vec2 = worker.transform.position

        (harvester.stage.tag: @switch) match
          case HarvestStage.MovingToResourceTag =>
            (state.entityOf(harvester.resourceId), state.resources.get(harvester.resourceId.value)) match
              case (Some(resBase), Some(resNode)) if !resNode.isDepleted =>
                val reach: Fixed = worker.transform.radius + resBase.transform.radius + HarvestReachMargin
                val resourcePos: Vec2 = resBase.transform.position
                if workerPos.distanceSquaredTo(resourcePos) > reach.squared then
                  ensureMovingToward(workerId, resourcePos, state, deltas)
                else if occupancy.tryClaim(harvester.resourceId) then
                  deltas += WorldDelta.SetOrderQueue(workerId, OrderQueue.Empty)
                  deltas += WorldDelta.SetHarvesterState(
                    workerId,
                    Some(harvester.copy(stage = HarvestStage.Gathering(HarvestDurationTicks))),
                  )
                else
                  waitOrSwitchPatch(workerId, harvester, resNode.kind, resourcePos, occupancy, state, deltas)
              case _ =>
                deltas += WorldDelta.SetHarvesterState(workerId, None)
                deltas += WorldDelta.SetOrderQueue(workerId, OrderQueue.Empty)

          case HarvestStage.GatheringTag =>
            val ticksRemaining: Int = harvester.stage.asInstanceOf[HarvestStage.Gathering].ticksRemaining
            state.resources.get(harvester.resourceId.value) match
              case Some(resNode) if !resNode.isDepleted =>
                if ticksRemaining > CompleteThreshold then
                  deltas += WorldDelta.SetHarvesterState(
                    workerId,
                    Some(harvester.copy(stage = HarvestStage.Gathering(ticksRemaining - TickDecrement))),
                  )
                else
                  val taken: Int = math.min(CarryCapacity, resNode.remaining)
                  val dropoffOpt: Option[(EntityId, EntityBase)] =
                    resolveDropoff(harvester, worker.owner, workerPos, state)
                  deltas += WorldDelta.DepleteResource(harvester.resourceId, taken)
                  dropoffOpt match
                    case Some((dropoffId, dropoffBase)) =>
                      deltas += WorldDelta.SetHarvesterState(
                        workerId,
                        Some(
                          harvester.copy(
                            dropoffId = Some(dropoffId),
                            carryingKind = Some(resNode.kind),
                            carryingAmount = taken,
                            stage = HarvestStage.ReturningToDropoff,
                            dropoffVersion = state.dropoffVersion,
                          ),
                        ),
                      )
                      deltas += WorldDelta.SetOrderQueue(
                        workerId,
                        OrderQueue(Vector(UnitOrder.MoveTo(dropoffBase.transform.position))),
                      )
                    case None =>
                      deltas += WorldDelta.SetHarvesterState(workerId, None)
              case _ =>
                deltas += WorldDelta.SetHarvesterState(workerId, None)

          case HarvestStage.ReturningToDropoffTag =>
            val dropoffOpt: Option[(EntityId, EntityBase)] =
              resolveDropoff(harvester, worker.owner, workerPos, state)

            dropoffOpt match
              case Some((dropoffId, dropoffBase)) =>
                val reach: Fixed = worker.transform.radius + dropoffBase.transform.radius + HarvestReachMargin
                if workerPos.distanceSquaredTo(dropoffBase.transform.position) <= reach.squared then
                  harvester.carryingKind.foreach: kind =>
                    if harvester.carryingAmount > ZeroAmount then
                      val (m, g) = (kind.tag: @switch) match
                        case ResourceKind.MineralsTag => (harvester.carryingAmount, ZeroAmount)
                        case ResourceKind.GasTag      => (ZeroAmount, harvester.carryingAmount)
                        case other => throw IllegalStateException(s"Unhandled ResourceKind tag: $other")
                      deltas += WorldDelta.AddResources(worker.owner, m, g)
                      events += GameEvent.ResourcesDeposited(worker.owner, kind, harvester.carryingAmount)
                  val updatedHarvester: HarvesterState = harvester.copy(
                    dropoffId = Some(dropoffId),
                    carryingKind = None,
                    carryingAmount = ZeroAmount,
                    stage = HarvestStage.MovingToResource,
                    dropoffVersion = state.dropoffVersion,
                  )
                  deltas += WorldDelta.SetHarvesterState(workerId, Some(updatedHarvester))
                  state.entityOf(harvester.resourceId).foreach: resBase =>
                    deltas += WorldDelta.SetOrderQueue(
                      workerId,
                      OrderQueue(Vector(UnitOrder.MoveTo(resBase.transform.position))),
                    )
                else
                  if harvester.dropoffVersion != state.dropoffVersion || !harvester.dropoffId.contains(dropoffId) then
                    deltas += WorldDelta.SetHarvesterState(
                      workerId,
                      Some(harvester.copy(dropoffId = Some(dropoffId), dropoffVersion = state.dropoffVersion)),
                    )
                  ensureMovingToward(workerId, dropoffBase.transform.position, state, deltas)
              case None =>
                deltas += WorldDelta.SetHarvesterState(workerId, None)

          case other =>
            throw IllegalStateException(s"Unhandled HarvestStage tag: $other")
  end stepHarvesters

  /** Handles a worker that reached a busy node: it switches to a less crowded mineral patch, or stands and waits for
    * its turn. Workers on gas always wait, so they never leave the geyser the player picked.
    */
  private def waitOrSwitchPatch(
    workerId: EntityId,
    harvester: HarvesterState,
    kind: ResourceKind,
    resourcePos: Vec2,
    occupancy: NodeOccupancy,
    state: GameState,
    deltas: scala.collection.mutable.Builder[WorldDelta, Vector[WorldDelta]],
  ): Unit =
    val switchTo: Option[(EntityId, EntityBase)] =
      if kind == ResourceKind.Minerals then occupancy.switchPatch(harvester.resourceId, resourcePos) else None
    switchTo match
      case Some((patchId, patchBase)) =>
        deltas += WorldDelta.SetHarvesterState(workerId, Some(harvester.copy(resourceId = patchId)))
        deltas += WorldDelta.SetOrderQueue(
          workerId,
          OrderQueue(Vector(UnitOrder.MoveTo(patchBase.transform.position))),
        )
      case None =>
        if state.orders.get(workerId.value).exists(!_.isEmpty) then
          deltas += WorldDelta.SetOrderQueue(workerId, OrderQueue.Empty)
  end waitOrSwitchPatch

  private def ensureMovingToward(
    workerId: EntityId,
    target: Vec2,
    state: GameState,
    deltas: scala.collection.mutable.Builder[WorldDelta, Vector[WorldDelta]],
  ): Unit =
    val alreadyHeading: Boolean = state.orders.get(workerId.value).flatMap(_.current) match
      case Some(UnitOrder.MoveTo(existing)) if existing == target => true
      case _                                                      => false
    if !alreadyHeading then
      deltas += WorldDelta.SetOrderQueue(workerId, OrderQueue(Vector(UnitOrder.MoveTo(target))))
  end ensureMovingToward

  private def resolveDropoff(
    harvester: HarvesterState,
    owner: PlayerId,
    from: Vec2,
    state: GameState,
  ): Option[(EntityId, EntityBase)] =
    if harvester.dropoffVersion == state.dropoffVersion then
      harvester.dropoffId match
        case Some(cachedId) =>
          state.entityOf(cachedId) match
            case Some(base) => Some((cachedId, base))
            case None       => findNearestDropoff(owner, from, state)
        case None =>
          findNearestDropoff(owner, from, state)
    else
      findNearestDropoff(owner, from, state)
  end resolveDropoff

  private def findNearestDropoff(
    owner: PlayerId,
    from: Vec2,
    state: GameState,
  ): Option[(EntityId, EntityBase)] =
    state.dropoffs.get(owner.value) match
      case None =>
        None
      case Some(playerDropoffs) =>
        var bestId: Int = NoEntityId
        var bestBase: EntityBase | Null = null
        var bestDistSq: Fixed = Fixed.MaxValue
        playerDropoffs.foreach: id =>
          state.entities.get(id.value).foreach: base =>
            val distSq: Fixed = base.transform.position.distanceSquaredTo(from)
            if bestId == NoEntityId || distSq < bestDistSq then
              bestId = id.value
              bestBase = base
              bestDistSq = distSq
        if bestId == NoEntityId then None
        else Some((EntityId(bestId), bestBase.nn))
  end findNearestDropoff

  private def computeSpawnPosition(
    building: EntityBase,
    unitSpec: UnitSpec,
    rallyPoint: Option[Vec2],
    state: GameState,
    rules: GameRules,
  ): Vec2 =
    val targetPos: Vec2 = rallyPoint.getOrElse(
      Vec2(building.transform.position.x, building.transform.position.y + DefaultRallyOffset),
    )
    if unitSpec.layer == MovementLayer.Ground then
      val footprint: Int = if building.spec.isBuilding then building.spec.footprintTiles else TileStep
      val anchor: TileCoord = Reducer.buildingAnchorFromCenter(building.transform.position, footprint)
      findPerimeterSpawn(anchor, footprint, unitSpec.radius, targetPos, state, rules)
        .getOrElse(radialFallbackSpawn(building, unitSpec, targetPos, rules))
    else
      radialFallbackSpawn(building, unitSpec, targetPos, rules)
  end computeSpawnPosition

  /** Searches expanding tile rings around a building's footprint for the passable spawn tile closest to `targetPos`. */
  private def findPerimeterSpawn(
    anchor: TileCoord,
    footprint: Int,
    unitRadius: Fixed,
    targetPos: Vec2,
    state: GameState,
    rules: GameRules,
  ): Option[Vec2] =
    var ring: Int = TileStep
    var best: Option[Vec2] = None
    while ring <= MaxSpawnSearchRings && best.isEmpty do
      val minTx: Int = anchor.x - ring
      val maxTx: Int = anchor.x + footprint - TileStep + ring
      val minTy: Int = anchor.y - ring
      val maxTy: Int = anchor.y + footprint - TileStep + ring
      var bestDistSq: Fixed = Fixed.Zero
      var ty: Int = minTy
      while ty <= maxTy do
        var tx: Int = minTx
        while tx <= maxTx do
          val onRing: Boolean = tx == minTx || tx == maxTx || ty == minTy || ty == maxTy
          if onRing && rules.map.inBounds(tx, ty) then
            val candidate: Vec2 = rules.map.tileCenter(TileCoord(tx, ty))
            if MovementPhase.canOccupy(candidate, unitRadius, rules.map, state.dynamicBlocked) then
              val distSq: Fixed = candidate.distanceSquaredTo(targetPos)
              if best.isEmpty || distSq < bestDistSq then
                best = Some(candidate)
                bestDistSq = distSq
          tx += TileStep
        ty += TileStep
      ring += TileStep
    best
  end findPerimeterSpawn

  private def radialFallbackSpawn(
    building: EntityBase,
    unitSpec: UnitSpec,
    targetPos: Vec2,
    rules: GameRules,
  ): Vec2 =
    val offsetDist: Fixed = building.transform.radius + unitSpec.radius + SpawnOffsetMargin
    val dir: Vec2 =
      val v: Vec2 = (targetPos - building.transform.position).normalized
      if v.isZero then Vec2.UnitY else v
    rules.map.clampToBounds(building.transform.position + (dir * offsetDist), unitSpec.radius)
  end radialFallbackSpawn

end EconomyPhase
