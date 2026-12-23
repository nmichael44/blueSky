package bluesky.core.sim

import bluesky.core.math.Vec2
import bluesky.core.model.*
import bluesky.core.world.{ SpatialGrid, VisionGrid }
import scala.annotation.switch
import scala.collection.immutable.{ BitSet, IntMap }

object Simulation:

  type Phase = (GameState, GameRules) => (Vector[WorldDelta], Vector[GameEvent])

  private val PostCombatPhases: List[Phase] = List(
    ResolutionPhase.run,
    SpatialPhase.run,
    VisionPhase.run,
  )

  /** Advances the simulation by exactly one deterministic logical tick. */
  def step(
    state: GameState,
    commands: Vector[PlayerCommand],
    rules: GameRules,
  ): (GameState, Vector[GameEvent]) =
    val eventsBuilder = Vector.newBuilder[GameEvent]

    val (cmdDeltas, cmdEvents) = CommandPhase.run(state, commands, rules)
    eventsBuilder ++= cmdEvents
    val (afterCommands, cmdReduceEvents) = Reducer.applyDeltas(state, cmdDeltas, rules)
    eventsBuilder ++= cmdReduceEvents

    val (econDeltas, econEvents) = EconomyPhase.run(afterCommands, rules)
    eventsBuilder ++= econEvents
    val (afterEconomy, econReduceEvents) = Reducer.applyDeltas(afterCommands, econDeltas, rules)
    eventsBuilder ++= econReduceEvents

    val (moveDeltas, moveEvents, acquiredTargets) = MovementPhase.runWithTargets(afterEconomy, rules)
    eventsBuilder ++= moveEvents
    val (afterMove, moveReduceEvents) = Reducer.applyDeltas(afterEconomy, moveDeltas, rules)
    eventsBuilder ++= moveReduceEvents

    val (combatDeltas, combatEvents) = CombatPhase.run(afterMove, rules, acquiredTargets)
    eventsBuilder ++= combatEvents
    val (afterCombat, combatReduceEvents) = Reducer.applyDeltas(afterMove, combatDeltas, rules)
    eventsBuilder ++= combatReduceEvents

    val afterPhases: GameState =
      PostCombatPhases.foldLeft(afterCombat): (currentState, phase) =>
        val (phaseDeltas, phaseEvents) = phase(currentState, rules)
        eventsBuilder ++= phaseEvents
        val (nextState, reduceEvents) = Reducer.applyDeltas(currentState, phaseDeltas, rules)
        eventsBuilder ++= reduceEvents
        nextState

    val (finalState, tickEvents) = Reducer.applyDeltas(afterPhases, Vector(WorldDelta.AdvanceTick), rules)
    eventsBuilder ++= tickEvents

    (finalState, eventsBuilder.result())
  end step

  /** Pure headless runner for deterministic replay verification and tests. */
  def runScript(
    initial: GameState,
    rules: GameRules,
    commandsByTick: Map[Tick, Vector[PlayerCommand]],
    totalTicks: Long,
  ): (GameState, Vector[GameEvent]) =
    val eventsBuilder = Vector.newBuilder[GameEvent]
    var current: GameState = initial
    var remaining: Long = totalTicks
    while remaining > ZeroTicks do
      val tickCommands: Vector[PlayerCommand] = commandsByTick.getOrElse(current.tick, Vector.empty)
      val (next, emitted) = step(current, tickCommands, rules)
      current = next
      eventsBuilder ++= emitted
      remaining -= OneTick
    (current, eventsBuilder.result())
  end runScript

  private inline val ZeroTicks = 0L
  private inline val OneTick = 1L

end Simulation

object CommandPhase:
  private inline val ConstructionRefundPercent = 80
  private inline val PercentScale = 100

  private val EmptyResult: (Vector[WorldDelta], Vector[GameEvent]) = (Vector.empty, Vector.empty)

  private final case class PendingBalance(minerals: Int, gas: Int)

  def run(
    state: GameState,
    commands: Vector[PlayerCommand],
    rules: GameRules,
  ): (Vector[WorldDelta], Vector[GameEvent]) =
    if commands.isEmpty then EmptyResult
    else runNonEmpty(state, commands, rules)
  end run

  private def runNonEmpty(
    state: GameState,
    commands: Vector[PlayerCommand],
    rules: GameRules,
  ): (Vector[WorldDelta], Vector[GameEvent]) =
    val ordered: Vector[PlayerCommand] =
      if commands.size == 1 then commands
      else
        commands.zipWithIndex
          .sortBy((cmd, idx) => (cmd.playerId.value, idx))
          .map(_._1)

    val deltas = Vector.newBuilder[WorldDelta]
    val events = Vector.newBuilder[GameEvent]
    var pendingOrders: IntMap[OrderQueue] = IntMap.empty
    // Harvesting as already changed by earlier commands this tick (`None` = ended), e.g. a gather then a return cargo.
    var pendingHarvesters: IntMap[Option[HarvesterState]] = IntMap.empty

    def currentHarvester(entityId: EntityId): Option[HarvesterState] =
      pendingHarvesters.getOrElse(entityId.value, state.harvesters.get(entityId.value))
    end currentHarvester

    def setHarvester(entityId: EntityId, harvester: Option[HarvesterState]): Unit =
      pendingHarvesters = pendingHarvesters.updated(entityId.value, harvester)
      deltas += WorldDelta.SetHarvesterState(entityId, harvester)
    end setHarvester

    var pendingBalances: IntMap[PendingBalance] = IntMap.empty
    // Production queues as already modified by earlier commands this tick, so queue indices stay consistent.
    var pendingQueues: IntMap[ProductionQueue] = IntMap.empty
    // Buildings already cancelled this tick, so a repeated command cannot refund the same building twice.
    var cancelledBuildings: BitSet = BitSet.empty

    ordered.foreach: cmd =>
      (cmd.payload.tag: @switch) match
        case CommandPayload.SpawnUnitTag =>
          val p: CommandPayload.SpawnUnit = cmd.payload.asInstanceOf[CommandPayload.SpawnUnit]
          deltas += WorldDelta.SpawnEntity(p.kind, cmd.playerId, p.position)

        case CommandPayload.SpawnResourceNodeTag =>
          val p: CommandPayload.SpawnResourceNode = cmd.payload.asInstanceOf[CommandPayload.SpawnResourceNode]
          deltas += WorldDelta.SpawnResource(p.kind, p.position, p.amount)

        case CommandPayload.IssueOrderTag =>
          val p: CommandPayload.IssueOrder = cmd.payload.asInstanceOf[CommandPayload.IssueOrder]
          p.entityIds.foreach: entityId =>
            state.entityOf(entityId) match
              case Some(base) if base.owner == cmd.playerId =>
                if base.spec.isBuilding then
                  if state.producers.contains(entityId.value) then
                    if p.order.tag == UnitOrder.StopTag then
                      deltas += WorldDelta.SetRallyPoint(entityId, None, Vector.empty, queued = false)
                      events += GameEvent.OrderIssued(entityId, UnitOrder.Stop, queued = false)
                    else if p.order.tag != UnitOrder.BuildTag then
                      val targetPosOpt: Option[Vec2] = rallyTargetPosition(p.order, state)
                      deltas += WorldDelta.SetRallyPoint(entityId, targetPosOpt, Vector(p.order), p.queued)
                      events += GameEvent.OrderIssued(entityId, p.order, p.queued)
                else if p.order.tag == UnitOrder.GatherTag then
                  val gather: UnitOrder.Gather = p.order.asInstanceOf[UnitOrder.Gather]
                  val canGather: Boolean =
                    base.spec.isWorker && state.resources.contains(gather.resourceId.value)
                  if canGather then
                    val harvester: HarvesterState = HarvesterState(
                      resourceId = gather.resourceId,
                      dropoffId = None,
                      stage = HarvestStage.MovingToResource,
                      dropoffVersion = 0,
                    )
                    setHarvester(entityId, Some(harvester))
                    events += GameEvent.OrderIssued(entityId, p.order, queued = false)
                  else
                    events += GameEvent.CommandRejected(cmd.playerId, s"Cannot gather with entity ${entityId.value}")
                else
                  if !p.queued && currentHarvester(entityId).isDefined then setHarvester(entityId, None)
                  val existing: OrderQueue =
                    pendingOrders.getOrElse(entityId.value, state.orders.getOrElse(entityId.value, OrderQueue.Empty))
                  val effectiveOrder: UnitOrder =
                    resolveIssuedOrder(p.order, base.transform.position, existing, p.queued, state)
                  val updated: OrderQueue =
                    if p.queued then existing.enqueue(effectiveOrder) else existing.replace(effectiveOrder)
                  pendingOrders = pendingOrders.updated(entityId.value, updated)
                  deltas += WorldDelta.SetOrderQueue(entityId, updated)
                  events += GameEvent.OrderIssued(entityId, effectiveOrder, p.queued)
              case _ =>
                events += GameEvent.CommandRejected(cmd.playerId, s"Cannot order entity ${entityId.value}")

        case CommandPayload.StopUnitsTag =>
          val p: CommandPayload.StopUnits = cmd.payload.asInstanceOf[CommandPayload.StopUnits]
          p.entityIds.foreach: entityId =>
            state.entityOf(entityId) match
              case Some(base) if base.owner == cmd.playerId =>
                if state.producers.contains(entityId.value) then
                  deltas += WorldDelta.SetRallyPoint(entityId, None, Vector.empty, queued = false)
                if currentHarvester(entityId).isDefined then setHarvester(entityId, None)
                pendingOrders = pendingOrders.updated(entityId.value, OrderQueue.Empty)
                deltas += WorldDelta.SetOrderQueue(entityId, OrderQueue.Empty)
                events += GameEvent.OrderIssued(entityId, UnitOrder.Stop, queued = false)
              case _ =>
                events += GameEvent.CommandRejected(cmd.playerId, s"Cannot stop entity ${entityId.value}")

        case CommandPayload.ReturnCargoTag =>
          val p: CommandPayload.ReturnCargo = cmd.payload.asInstanceOf[CommandPayload.ReturnCargo]
          p.entityIds.foreach: entityId =>
            state.entityOf(entityId) match
              case Some(base) if base.owner == cmd.playerId && state.dropoffs.contains(cmd.playerId.value) =>
                state.cargo.get(entityId.value).foreach: cargo =>
                  val resourceId: EntityId = currentHarvester(entityId)
                    .map(_.resourceId)
                    .getOrElse(EconomyPhase.nodeAfterDelivery(state, base, cargo.kind))
                  val returning: HarvesterState = HarvesterState(
                    resourceId = resourceId,
                    dropoffId = None,
                    stage = HarvestStage.ReturningToDropoff,
                    dropoffVersion = 0,
                  )
                  setHarvester(entityId, Some(returning))
              case _ =>
                events += GameEvent.CommandRejected(cmd.playerId, s"Cannot return cargo of entity ${entityId.value}")

        case CommandPayload.TrainUnitTag =>
          val p: CommandPayload.TrainUnit = cmd.payload.asInstanceOf[CommandPayload.TrainUnit]
          handleTrainUnit(state, cmd.playerId, p.buildingId, p.unitKind, rules, pendingBalances, deltas, events)
            .foreach: remaining =>
              pendingBalances = pendingBalances.updated(cmd.playerId.value, remaining)
              val queue: ProductionQueue = currentQueue(state, pendingQueues, p.buildingId)
              pendingQueues = pendingQueues.updated(p.buildingId.value, queue.enqueue(trainingItem(p.unitKind, rules)))

        case CommandPayload.CancelProductionTag =>
          val p: CommandPayload.CancelProduction = cmd.payload.asInstanceOf[CommandPayload.CancelProduction]
          state.entityOf(p.buildingId) match
            case Some(building) if building.owner == cmd.playerId =>
              val queue: ProductionQueue = currentQueue(state, pendingQueues, p.buildingId)
              if state.producers.contains(p.buildingId.value) && p.queueIndex >= 0 && p.queueIndex < queue.items.size
              then
                val item: ProductionItem = queue.items(p.queueIndex)
                val (refundMinerals, refundGas) = refundFor(item, rules)
                deltas += WorldDelta.RemoveProductionItem(p.buildingId, p.queueIndex)
                if refundMinerals != 0 || refundGas != 0 then
                  deltas += WorldDelta.AddResources(cmd.playerId, refundMinerals, refundGas)
                events += GameEvent.ProductionCancelled(
                  p.buildingId,
                  item.unitKind,
                  cmd.playerId,
                  refundMinerals,
                  refundGas,
                )
                pendingQueues = pendingQueues.updated(p.buildingId.value, queue.removeAt(p.queueIndex))
                pendingBalances = creditRefund(state, cmd.playerId, pendingBalances, refundMinerals, refundGas)
              else
                events += GameEvent.CommandRejected(
                  cmd.playerId,
                  s"No production slot ${p.queueIndex} at building ${p.buildingId.value}",
                )
            case _ =>
              events += GameEvent.CommandRejected(
                cmd.playerId,
                s"Cannot cancel production at building ${p.buildingId.value}",
              )

        case CommandPayload.CancelConstructionTag =>
          val buildingId: EntityId = cmd.payload.asInstanceOf[CommandPayload.CancelConstruction].buildingId
          val key: Int = buildingId.value
          state.entityOf(buildingId) match
            case Some(building)
                if building.owner == cmd.playerId && state.underConstruction.contains(key) &&
                  !cancelledBuildings.contains(key) =>
              val (refundMinerals, refundGas) = constructionRefund(building.spec)
              deltas += WorldDelta.DestroyEntity(buildingId)
              if refundMinerals != 0 || refundGas != 0 then
                deltas += WorldDelta.AddResources(cmd.playerId, refundMinerals, refundGas)
              events += GameEvent.ConstructionCancelled(
                buildingId,
                building.kind,
                cmd.playerId,
                refundMinerals,
                refundGas,
              )
              cancelledBuildings = cancelledBuildings + key
              pendingBalances = creditRefund(state, cmd.playerId, pendingBalances, refundMinerals, refundGas)
            case _ =>
              events += GameEvent.CommandRejected(cmd.playerId, s"Cannot cancel construction of building $key")

        case CommandPayload.PlaceBuildingTag =>
          val p: CommandPayload.PlaceBuilding = cmd.payload.asInstanceOf[CommandPayload.PlaceBuilding]
          pendingBalances = handlePlaceBuilding(
            state,
            cmd.playerId,
            p.workerId,
            p.buildingKind,
            p.anchor,
            rules,
            pendingBalances,
            deltas,
            events,
          )

        case CommandPayload.DebugDealDamageTag =>
          val p: CommandPayload.DebugDealDamage = cmd.payload.asInstanceOf[CommandPayload.DebugDealDamage]
          deltas += WorldDelta.DealDamage(p.target, p.amount)

        case other =>
          throw IllegalStateException(s"Unhandled CommandPayload tag: $other")

    (deltas.result(), events.result())
  end runNonEmpty

  private def resolveIssuedOrder(
    order: UnitOrder,
    unitPos: Vec2,
    existing: OrderQueue,
    queued: Boolean,
    state: GameState,
  ): UnitOrder =
    if order.tag == UnitOrder.PatrolTag then
      val patrol: UnitOrder.Patrol = order.asInstanceOf[UnitOrder.Patrol]
      if patrol.returnPoint.isDefined then patrol
      else
        val origin: Vec2 =
          if queued then existing.orders.lastOption.flatMap(rallyTargetPosition(_, state)).getOrElse(unitPos)
          else unitPos
        UnitOrder.Patrol(patrol.target, Some(origin))
    else order
  end resolveIssuedOrder

  private def rallyTargetPosition(order: UnitOrder, state: GameState): Option[Vec2] =
    (order.tag: @switch) match
      case UnitOrder.MoveToTag     => Some(order.asInstanceOf[UnitOrder.MoveTo].target)
      case UnitOrder.AttackMoveTag => Some(order.asInstanceOf[UnitOrder.AttackMove].target)
      case UnitOrder.PatrolTag     => Some(order.asInstanceOf[UnitOrder.Patrol].target)
      case UnitOrder.AttackTag =>
        state.entityOf(order.asInstanceOf[UnitOrder.Attack].targetId).map(_.transform.position)
      case UnitOrder.GatherTag =>
        state.entityOf(order.asInstanceOf[UnitOrder.Gather].resourceId).map(_.transform.position)
      case _ => None
  end rallyTargetPosition

  /** Returns the player's new pending balance when the item was enqueued, or `None` when the command was rejected. */
  private def handleTrainUnit(
    state: GameState,
    playerId: PlayerId,
    buildingId: EntityId,
    unitKind: UnitKindId,
    rules: GameRules,
    pendingBalances: IntMap[PendingBalance],
    deltas: scala.collection.mutable.Builder[WorldDelta, Vector[WorldDelta]],
    events: scala.collection.mutable.Builder[GameEvent, Vector[GameEvent]],
  ): Option[PendingBalance] =
    (
      state.entityOf(buildingId),
      state.producers.get(buildingId.value),
      rules.specOf(unitKind),
      state.playerOf(playerId),
    ) match
      case (Some(building), Some(_), Some(unitSpec), Some(player))
          if building.owner == playerId && !state.underConstruction.contains(buildingId.value) =>
        val buildingAllows: Boolean = building.spec.trainableKinds.contains(unitKind)
        val missingPrereq: Option[UnitKindId] =
          unitSpec.prerequisites.find(req => !state.hasCompletedBuilding(playerId, req))
        var availMinerals: Int = player.minerals
        var availGas: Int = player.gas
        pendingBalances.get(playerId.value) match
          case Some(b) =>
            availMinerals = b.minerals
            availGas = b.gas
          case None => ()
        if !buildingAllows then
          events += GameEvent.CommandRejected(playerId, s"Building ${buildingId.value} cannot train ${unitSpec.name}")
          None
        else if missingPrereq.isDefined then
          events += GameEvent.TechPrerequisiteMissing(playerId, missingPrereq.get)
          None
        else if availMinerals < unitSpec.mineralCost then
          events += GameEvent.InsufficientResources(playerId, ResourceKind.Minerals)
          None
        else if availGas < unitSpec.gasCost then
          events += GameEvent.InsufficientResources(playerId, ResourceKind.Gas)
          None
        else
          deltas += WorldDelta.SpendResources(playerId, unitSpec.mineralCost, unitSpec.gasCost)
          deltas += WorldDelta.EnqueueProduction(buildingId, trainingItem(unitKind, rules))
          Some(PendingBalance(availMinerals - unitSpec.mineralCost, availGas - unitSpec.gasCost))
      case _ =>
        events += GameEvent.CommandRejected(
          playerId,
          s"Cannot train unit ${unitKind.value} at building ${buildingId.value}",
        )
        None
  end handleTrainUnit

  /** Fresh `ProductionItem` for `unitKind` with at least one tick of build time. */
  private def trainingItem(unitKind: UnitKindId, rules: GameRules): ProductionItem =
    val ticks: Int = math.max(1, rules.specOf(unitKind).fold(1)(_.buildTicks))
    ProductionItem(unitKind = unitKind, ticksRemaining = ticks, totalTicks = ticks)
  end trainingItem

  private def currentQueue(
    state: GameState,
    pendingQueues: IntMap[ProductionQueue],
    buildingId: EntityId,
  ): ProductionQueue =
    pendingQueues.getOrElse(
      buildingId.value,
      state.producers.getOrElse(buildingId.value, ProductionQueue.Empty),
    )
  end currentQueue

  /** Refund `(minerals, gas)` for cancelling `item`: always its full cost, whether queued or already training
    * (SC2 semantics for units; only cancelling a building under construction is partially refunded).
    */
  private def refundFor(item: ProductionItem, rules: GameRules): (Int, Int) =
    rules.specOf(item.unitKind).fold((0, 0))(spec => (spec.mineralCost, spec.gasCost))
  end refundFor

  /** Refund `(minerals, gas)` for cancelling a building under construction: 80% of its cost, rounded down,
    * regardless of construction progress.
    */
  def constructionRefund(spec: UnitSpec): (Int, Int) =
    (
      spec.mineralCost * ConstructionRefundPercent / PercentScale,
      spec.gasCost * ConstructionRefundPercent / PercentScale,
    )
  end constructionRefund

  /** Adds a refund to the player's pending balance so later commands this tick can spend it. */
  private def creditRefund(
    state: GameState,
    playerId: PlayerId,
    pendingBalances: IntMap[PendingBalance],
    minerals: Int,
    gas: Int,
  ): IntMap[PendingBalance] =
    state.playerOf(playerId) match
      case Some(player) =>
        val avail: PendingBalance =
          pendingBalances.getOrElse(playerId.value, PendingBalance(player.minerals, player.gas))
        pendingBalances.updated(playerId.value, PendingBalance(avail.minerals + minerals, avail.gas + gas))
      case None =>
        // Unreachable: only a player who paid for the item or building can cancel it, and players are never removed.
        throw IllegalStateException(s"Refund for unknown player ${playerId.value}")
  end creditRefund

  private def handlePlaceBuilding(
    state: GameState,
    playerId: PlayerId,
    workerId: EntityId,
    buildingKind: UnitKindId,
    anchor: TileCoord,
    rules: GameRules,
    pendingBalances: IntMap[PendingBalance],
    deltas: scala.collection.mutable.Builder[WorldDelta, Vector[WorldDelta]],
    events: scala.collection.mutable.Builder[GameEvent, Vector[GameEvent]],
  ): IntMap[PendingBalance] =
    (state.entityOf(workerId), rules.specOf(buildingKind), state.playerOf(playerId)) match
      case (Some(worker), Some(buildingSpec), Some(player))
          if worker.owner == playerId && worker.spec.isWorker && buildingSpec.isBuilding =>
        val missingPrereq: Option[UnitKindId] =
          buildingSpec.prerequisites.find(req => !state.hasCompletedBuilding(playerId, req))
        var availMinerals: Int = player.minerals
        var availGas: Int = player.gas
        pendingBalances.get(playerId.value) match
          case Some(b) =>
            availMinerals = b.minerals
            availGas = b.gas
          case None => ()
        if missingPrereq.isDefined then
          events += GameEvent.TechPrerequisiteMissing(playerId, missingPrereq.get)
          pendingBalances
        else if availMinerals < buildingSpec.mineralCost then
          events += GameEvent.InsufficientResources(playerId, ResourceKind.Minerals)
          pendingBalances
        else if availGas < buildingSpec.gasCost then
          events += GameEvent.InsufficientResources(playerId, ResourceKind.Gas)
          pendingBalances
        else if !Reducer.canPlaceFootprint(state.dynamicBlocked, rules.map, anchor, buildingSpec.footprintTiles) then
          events += GameEvent.PlacementBlocked(playerId, anchor)
          pendingBalances
        else
          deltas += WorldDelta.SpendResources(playerId, buildingSpec.mineralCost, buildingSpec.gasCost)
          deltas += WorldDelta.StartBuilding(buildingKind, playerId, anchor, Some(workerId))
          pendingBalances.updated(
            playerId.value,
            PendingBalance(availMinerals - buildingSpec.mineralCost, availGas - buildingSpec.gasCost),
          )
      case _ =>
        events += GameEvent.CommandRejected(
          playerId,
          s"Cannot place building ${buildingKind.value} with worker ${workerId.value}",
        )
        pendingBalances
  end handlePlaceBuilding

end CommandPhase

object ResolutionPhase:
  private val EmptyResult: (Vector[WorldDelta], Vector[GameEvent]) = (Vector.empty, Vector.empty)

  def run(
    state: GameState,
    rules: GameRules,
  ): (Vector[WorldDelta], Vector[GameEvent]) =
    if state.vitals.forall((_, vitals) => vitals.isAlive) then EmptyResult
    else
      // `IntMap` iterates in strict ascending key order, so DestroyEntity deltas are already sorted.
      val deaths: Vector[WorldDelta] =
        state.vitals.iterator
          .collect:
            case (id, vitals) if !vitals.isAlive => WorldDelta.DestroyEntity(EntityId(id))
          .toVector
      (deaths, Vector.empty)
  end run

end ResolutionPhase

object SpatialPhase:

  def run(
    state: GameState,
    rules: GameRules,
  ): (Vector[WorldDelta], Vector[GameEvent]) =
    val grid: SpatialGrid = SpatialGrid.build(
      mapWidth = rules.map.width,
      mapHeight = rules.map.height,
      entities = state.entities,
    )
    (Vector(WorldDelta.SetSpatialGrid(grid)), Vector.empty)
  end run

end SpatialPhase

object VisionPhase:

  def runForPlayer(playerId: PlayerId, state: GameState, rules: GameRules): VisionGrid =
    VisionGrid.update(
      previous = state.fogOfWar.get(playerId.value),
      map = rules.map,
      owner = playerId,
      entities = state.entities,
    )
  end runForPlayer

  def run(state: GameState, rules: GameRules): (Vector[WorldDelta], Vector[GameEvent]) =
    val updatedGrids: IntMap[VisionGrid] =
      state.players.keysIterator.foldLeft(IntMap.empty[VisionGrid]): (acc, rawPlayerId) =>
        acc.updated(rawPlayerId, runForPlayer(PlayerId(rawPlayerId), state, rules))
    (Vector(WorldDelta.SetFogOfWar(updatedGrids)), Vector.empty)
  end run

end VisionPhase
