package bluesky.core.sim

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.*
import bluesky.core.util.IntMapOps.*
import scala.annotation.switch
import scala.collection.immutable.IntMap

/** Pure economy phase: construction progress, unit production queues, and worker harvesting FSM. */
object EconomyPhase:
  private inline val MineralCarryCapacity = 5
  private inline val GasCarryCapacity = 4
  private inline val MineralHarvestDurationTicks = 40
  private inline val GasHarvestDurationTicks = 23
  private inline val NoEntityId = -1
  private inline val BuildingReachMarginNum = 1L
  private inline val BuildingReachMarginDen = 4L
  private inline val ResourceReachMarginNum = 1L
  private inline val ResourceReachMarginDen = 4L
  private inline val SpawnOffsetMarginNum = 3L
  private inline val SpawnOffsetMarginDen = 4L
  private inline val MaxSpawnSearchRings = 4
  private inline val DefaultRallyOffsetTiles = 4
  private inline val PatchSwitchRadiusTiles = 10

  private val BuildingReachMargin: Fixed = Fixed.fromRatio(BuildingReachMarginNum, BuildingReachMarginDen)
  private val ResourceReachMargin: Fixed = Fixed.fromRatio(ResourceReachMarginNum, ResourceReachMarginDen)
  private val SpawnOffsetMargin: Fixed = Fixed.fromRatio(SpawnOffsetMarginNum, SpawnOffsetMarginDen)
  private val DefaultRallyOffset: Fixed = Fixed.fromInt(DefaultRallyOffsetTiles)
  private val PatchSwitchRadiusSq: Fixed = Fixed.fromInt(PatchSwitchRadiusTiles).squared

  private def harvestDuration(kind: ResourceKind): Int =
    (kind.tag: @switch) match
      case ResourceKind.MineralsTag => MineralHarvestDurationTicks
      case ResourceKind.GasTag      => GasHarvestDurationTicks
      case other                    => throw IllegalStateException(s"Unhandled ResourceKind tag: $other")
  end harvestDuration

  private def carryCapacity(kind: ResourceKind): Int =
    (kind.tag: @switch) match
      case ResourceKind.MineralsTag => MineralCarryCapacity
      case ResourceKind.GasTag      => GasCarryCapacity
      case other                    => throw IllegalStateException(s"Unhandled ResourceKind tag: $other")
  end carryCapacity

  /** Whether `worker` is close enough to extract from or deposit at `target`.
    *
    * For buildings (Command Bases and Refineries), distance is measured from the footprint walls — matching
    * `MovementPhase.canOccupy` — so workers walk up to the structure instead of stopping a tile away.
    */
  private def isInHarvestReach(worker: EntityBase, target: EntityBase): Boolean =
    val pos: Vec2 = worker.transform.position
    if target.spec.isBuilding then
      val fp: Int = target.spec.footprintTiles
      val anchor: TileCoord = Reducer.buildingAnchorFromCenter(target.transform.position, fp)
      val minX: Fixed = Fixed.fromInt(anchor.x)
      val minY: Fixed = Fixed.fromInt(anchor.y)
      val maxX: Fixed = Fixed.fromInt(anchor.x + fp)
      val maxY: Fixed = Fixed.fromInt(anchor.y + fp)
      val dx: Fixed = pos.x - pos.x.clamp(minX, maxX)
      val dy: Fixed = pos.y - pos.y.clamp(minY, maxY)
      val reach: Fixed = worker.transform.radius + BuildingReachMargin
      dx.squared + dy.squared <= reach.squared
    else
      val reach: Fixed = worker.transform.radius + target.transform.radius + ResourceReachMargin
      pos.distanceSquaredTo(target.transform.position) <= reach.squared
  end isInHarvestReach

  /** Phase-local view of which resource nodes a worker is extracting from, and who is next in line for them.
    *
    * Only one worker extracts from a node at a time. A node counts as busy for the whole tick in which its worker
    * finishes, so the outcome never depends on whether that worker is visited before or after the one waiting.
    */
  private final class NodeOccupancy(state: GameState):
    // Ticks the extracting worker still needs, by node id. Nodes without an entry are free.
    private var busyTicks: IntMap[Int] =
      state.harvesters.valuesIterator.foldLeft(IntMap.empty[Int]): (acc, harvester) =>
        if harvester.stage.tag == HarvestStage.GatheringTag then
          val gathering: HarvestStage.Gathering = harvester.stage.asInstanceOf[HarvestStage.Gathering]
          acc.updated(harvester.resourceId.value, gathering.ticksRemaining)
        else acc

    // The worker that has waited longest at each node, by node id. Ties go to the lowest `EntityId`.
    private val nextInLine: IntMap[(EntityId, Tick)] =
      state.harvesters.foldLeft(IntMap.empty[(EntityId, Tick)]):
        case (acc, (rawId, harvester)) =>
          if harvester.stage.tag == HarvestStage.WaitingTag then
            val since: Tick = harvester.stage.asInstanceOf[HarvestStage.Waiting].since
            val nodeKey: Int = harvester.resourceId.value
            if acc.get(nodeKey).forall((_, earliest) => since.value < earliest.value) then
              acc.updated(nodeKey, (EntityId(rawId), since))
            else acc
          else acc

    /** Claims the node for `workerId`. Returns `false` when another worker is extracting from it or is next in line. */
    def tryClaim(resourceId: EntityId, workerId: EntityId, durationTicks: Int): Boolean =
      val isFree: Boolean =
        !busyTicks.hasKey(resourceId.value) && nextInLine.get(resourceId.value).forall((id, _) => id == workerId)
      if isFree then busyTicks = busyTicks.updated(resourceId.value, durationTicks)
      isFree
    end tryClaim

    /** Whether the worker extracting from this node is more than halfway through, so waiting for it is worthwhile. */
    def isPastHalfway(resourceId: EntityId, durationTicks: Int): Boolean =
      busyTicks.get(resourceId.value).exists(_ * 2 < durationTicks)
    end isPastHalfway

    /** The mineral patch nearest to `from` that no worker is extracting from or waiting for, within the patch switch
      * radius. Ties go to the lowest `EntityId`.
      */
    def nearestFreePatch(from: Vec2): Option[(EntityId, EntityBase)] =
      nearestNode(state, from, ResourceKind.Minerals): (rawId, distSq) =>
        distSq <= PatchSwitchRadiusSq && !busyTicks.hasKey(rawId) && !nextInLine.hasKey(rawId)
    end nearestFreePatch
  end NodeOccupancy

  /** The node of `kind` nearest to `from` that has not run out, among those whose raw id and squared distance satisfy
    * `isEligible`. Ties go to the lowest `EntityId`.
    */
  private def nearestNode(state: GameState, from: Vec2, kind: ResourceKind)(
    isEligible: (Int, Fixed) => Boolean,
  ): Option[(EntityId, EntityBase)] =
    var bestDistSq: Fixed = Fixed.MaxValue
    var bestId: Int = NoEntityId
    var bestBase: EntityBase | Null = null
    state.resources.foreachEntry: (rawId, node) =>
      if node.kind == kind && !node.isDepleted then
        val base: EntityBase | Null = state.entities.getOrNull(rawId)
        if base ne null then
          val distSq: Fixed = base.transform.position.distanceSquaredTo(from)
          if distSq < bestDistSq && isEligible(rawId, distSq) then
            bestDistSq = distSq
            bestId = rawId
            bestBase = base
    if bestId == NoEntityId then None
    else Some((EntityId(bestId), bestBase.nn))
  end nearestNode

  /** The nearest mineral patch with minerals left anywhere on the map, busy or not. */
  private def nearestPatchAnywhere(state: GameState, from: Vec2): Option[(EntityId, EntityBase)] =
    nearestNode(state, from, ResourceKind.Minerals)((_, _) => true)
  end nearestPatchAnywhere

  /** Where a worker that was not harvesting goes once it has delivered cargo of `kind`: the node of that kind nearest
    * to its dropoff that its owner can harvest. Without one this is an id that no entity has, so the worker looks for a
    * mineral patch after delivering.
    */
  private[sim] def nodeAfterDelivery(state: GameState, worker: EntityBase, kind: ResourceKind): EntityId =
    findNearestDropoff(worker.owner, worker.transform.position, state)
      .flatMap: (_, dropoff) =>
        nearestNode(state, dropoff.transform.position, kind): (rawId, _) =>
          state.isHarvestableBy(worker.owner, EntityId(rawId))
      .fold(EntityId(NoEntityId))((nodeId, _) => nodeId)
  end nodeAfterDelivery

  def run(state: GameState, rules: GameRules): (Vector[WorldDelta], Vector[GameEvent]) =
    val deltas = Vector.newBuilder[WorldDelta]
    val events = Vector.newBuilder[GameEvent]

    ConstructionPhase.step(state, rules, deltas)
    stepProduction(state, rules, deltas, events)
    stepQueuedGathers(state, deltas)
    stepHarvesters(state, deltas, events)

    (deltas.result(), events.result())
  end run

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
          if head.ticksRemaining > 1 then
            val updatedHead: ProductionItem = head.copy(ticksRemaining = head.ticksRemaining - 1)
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
    * `MoveTo -> Gather` rally). If that node cannot be harvested any more, the worker takes the nearest mineral patch
    * instead, and only drops the `Gather` when no patch is left.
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
            val target: Option[(EntityId, EntityBase)] =
              if state.isHarvestableBy(worker.owner, resourceId) then
                state.entityOf(resourceId).map((resourceId, _))
              else nearestPatchAnywhere(state, worker.transform.position)
            target match
              case Some((nodeId, resBase)) =>
                val harvester: HarvesterState = HarvesterState(
                  resourceId = nodeId,
                  dropoffId = None,
                  stage = HarvestStage.MovingToResource,
                  dropoffVersion = 0,
                )
                deltas += WorldDelta.SetHarvesterState(workerId, Some(harvester))
                deltas += WorldDelta.SetOrderQueue(
                  workerId,
                  OrderQueue(Vector(UnitOrder.MoveTo(resBase.transform.position))),
                )
              case None =>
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
        val cargo: Option[Cargo] = state.cargo.get(rawId)

        (harvester.stage.tag: @switch) match
          case HarvestStage.MovingToResourceTag | HarvestStage.WaitingTag =>
            (state.entityOf(harvester.resourceId), state.resources.get(harvester.resourceId.value)) match
              case (Some(resBase), Some(resNode)) if state.isHarvestableBy(worker.owner, harvester.resourceId) =>
                // Gas is collected at the walls of the refinery, which covers the whole geyser.
                val harvestTarget: EntityBase = resNode.refineryId.flatMap(state.entityOf).getOrElse(resBase)
                val resourcePos: Vec2 = resBase.transform.position
                val duration: Int = harvestDuration(resNode.kind)
                if !isInHarvestReach(worker, harvestTarget) then
                  // A waiting worker that was pushed out of reach gives up its place in line.
                  if harvester.stage.tag == HarvestStage.WaitingTag then
                    deltas += WorldDelta.SetHarvesterState(
                      workerId,
                      Some(harvester.copy(stage = HarvestStage.MovingToResource)),
                    )
                  ensureMovingToward(workerId, resourcePos, state, deltas)
                else if cargo.exists(_.kind == resNode.kind) then
                  // Already carrying this resource: deliver it first, then come back to this node. Cargo of the other
                  // kind does not stop the worker, but is lost once it finishes extracting here.
                  returnCargo(workerId, harvester, worker.owner, workerPos, state, deltas)
                else if occupancy.tryClaim(harvester.resourceId, workerId, duration) then
                  deltas += WorldDelta.SetOrderQueue(workerId, OrderQueue.Empty)
                  deltas += WorldDelta.SetHarvesterState(
                    workerId,
                    Some(harvester.copy(stage = HarvestStage.Gathering(duration))),
                  )
                else
                  waitOrSwitchPatch(workerId, harvester, resNode.kind, workerPos, occupancy, state, deltas)
              case _ if cargo.isDefined =>
                returnCargo(workerId, harvester, worker.owner, workerPos, state, deltas)
              case _ =>
                seekPatch(workerId, harvester, workerPos, occupancy, state, deltas)

          case HarvestStage.GatheringTag =>
            val ticksRemaining: Int = harvester.stage.asInstanceOf[HarvestStage.Gathering].ticksRemaining
            state.resources.get(harvester.resourceId.value) match
              case Some(resNode) if state.isHarvestableBy(worker.owner, harvester.resourceId) =>
                if ticksRemaining > 1 then
                  deltas += WorldDelta.SetHarvesterState(
                    workerId,
                    Some(harvester.copy(stage = HarvestStage.Gathering(ticksRemaining - 1))),
                  )
                else
                  val taken: Int = math.min(carryCapacity(resNode.kind), resNode.remaining)
                  deltas += WorldDelta.DepleteResource(harvester.resourceId, taken, worker.owner)
                  deltas += WorldDelta.SetCargo(workerId, Some(Cargo(resNode.kind, taken)))
                  returnCargo(workerId, harvester, worker.owner, workerPos, state, deltas)
              case _ =>
                seekPatch(workerId, harvester, workerPos, occupancy, state, deltas)

          case HarvestStage.ReturningToDropoffTag =>
            val dropoffOpt: Option[(EntityId, EntityBase)] =
              resolveDropoff(harvester, worker.owner, workerPos, state)

            dropoffOpt match
              case Some((dropoffId, dropoffBase)) =>
                if isInHarvestReach(worker, dropoffBase) then
                  cargo.foreach: carried =>
                    val (m, g) = (carried.kind.tag: @switch) match
                      case ResourceKind.MineralsTag => (carried.amount, 0)
                      case ResourceKind.GasTag      => (0, carried.amount)
                      case other => throw IllegalStateException(s"Unhandled ResourceKind tag: $other")
                    deltas += WorldDelta.AddResources(worker.owner, m, g)
                    deltas += WorldDelta.SetCargo(workerId, None)
                    events += GameEvent.ResourcesDeposited(worker.owner, carried.kind, carried.amount)
                  val updatedHarvester: HarvesterState = harvester.copy(
                    dropoffId = Some(dropoffId),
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

  /** Sends a loaded worker to its dropoff. Without any dropoff it stops harvesting but keeps its cargo. */
  private def returnCargo(
    workerId: EntityId,
    harvester: HarvesterState,
    owner: PlayerId,
    workerPos: Vec2,
    state: GameState,
    deltas: scala.collection.mutable.Builder[WorldDelta, Vector[WorldDelta]],
  ): Unit =
    resolveDropoff(harvester, owner, workerPos, state) match
      case Some((dropoffId, dropoffBase)) =>
        val returning: HarvesterState = harvester.copy(
          dropoffId = Some(dropoffId),
          stage = HarvestStage.ReturningToDropoff,
          dropoffVersion = state.dropoffVersion,
        )
        deltas += WorldDelta.SetHarvesterState(workerId, Some(returning))
        deltas += WorldDelta.SetOrderQueue(
          workerId,
          OrderQueue(Vector(UnitOrder.MoveTo(dropoffBase.transform.position))),
        )
      case None =>
        deltas += WorldDelta.SetHarvesterState(workerId, None)
        deltas += WorldDelta.SetOrderQueue(workerId, OrderQueue.Empty)
  end returnCargo

  /** Handles a worker that reached a busy node, following SC2. If the worker extracting there is more than halfway
    * through, this one waits to take over. Otherwise it leaves for the nearest free mineral patch, or waits when there
    * is none. Workers on gas always wait, so they never leave the geyser the player picked.
    */
  private def waitOrSwitchPatch(
    workerId: EntityId,
    harvester: HarvesterState,
    kind: ResourceKind,
    workerPos: Vec2,
    occupancy: NodeOccupancy,
    state: GameState,
    deltas: scala.collection.mutable.Builder[WorldDelta, Vector[WorldDelta]],
  ): Unit =
    val switchTo: Option[(EntityId, EntityBase)] =
      if kind == ResourceKind.Minerals && !occupancy.isPastHalfway(harvester.resourceId, MineralHarvestDurationTicks)
      then occupancy.nearestFreePatch(workerPos)
      else None
    switchTo match
      case Some((patchId, patchBase)) =>
        moveToPatch(workerId, harvester, patchId, patchBase, deltas)
      case None =>
        if harvester.stage.tag != HarvestStage.WaitingTag then
          deltas += WorldDelta.SetHarvesterState(
            workerId,
            Some(harvester.copy(stage = HarvestStage.Waiting(state.tick))),
          )
          deltas += WorldDelta.SetOrderQueue(workerId, OrderQueue.Empty)
  end waitOrSwitchPatch

  /** Finds new work for a worker whose node has run out or whose refinery is gone: a free mineral patch nearby, else
    * the nearest patch anywhere, even a busy one. The worker only goes idle when no mineral patch is left on the map.
    */
  private def seekPatch(
    workerId: EntityId,
    harvester: HarvesterState,
    workerPos: Vec2,
    occupancy: NodeOccupancy,
    state: GameState,
    deltas: scala.collection.mutable.Builder[WorldDelta, Vector[WorldDelta]],
  ): Unit =
    occupancy.nearestFreePatch(workerPos).orElse(nearestPatchAnywhere(state, workerPos)) match
      case Some((patchId, patchBase)) =>
        moveToPatch(workerId, harvester, patchId, patchBase, deltas)
      case None =>
        deltas += WorldDelta.SetHarvesterState(workerId, None)
        deltas += WorldDelta.SetOrderQueue(workerId, OrderQueue.Empty)
  end seekPatch

  private def moveToPatch(
    workerId: EntityId,
    harvester: HarvesterState,
    patchId: EntityId,
    patchBase: EntityBase,
    deltas: scala.collection.mutable.Builder[WorldDelta, Vector[WorldDelta]],
  ): Unit =
    deltas += WorldDelta.SetHarvesterState(
      workerId,
      Some(harvester.copy(resourceId = patchId, stage = HarvestStage.MovingToResource)),
    )
    deltas += WorldDelta.SetOrderQueue(
      workerId,
      OrderQueue(Vector(UnitOrder.MoveTo(patchBase.transform.position))),
    )
  end moveToPatch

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
      val footprint: Int = if building.spec.isBuilding then building.spec.footprintTiles else 1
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
    var ring: Int = 1
    var best: Option[Vec2] = None
    while ring <= MaxSpawnSearchRings && best.isEmpty do
      val minTx: Int = anchor.x - ring
      val maxTx: Int = anchor.x + footprint - 1 + ring
      val minTy: Int = anchor.y - ring
      val maxTy: Int = anchor.y + footprint - 1 + ring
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
          tx += 1
        ty += 1
      ring += 1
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
