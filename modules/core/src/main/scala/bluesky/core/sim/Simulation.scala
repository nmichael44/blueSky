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
    while remaining > 0L do
      val tickCommands: Vector[PlayerCommand] = commandsByTick.getOrElse(current.tick, Vector.empty)
      val (next, emitted) = step(current, tickCommands, rules)
      current = next
      eventsBuilder ++= emitted
      remaining -= 1L
    (current, eventsBuilder.result())
  end runScript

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

    def currentOrders(entityId: EntityId): OrderQueue =
      pendingOrders.getOrElse(entityId.value, state.orders.getOrElse(entityId.value, OrderQueue.Empty))
    end currentOrders

    // `Reducer` refunds the paid `Build` orders this drops, and later commands this tick can spend that money.
    def setOrders(entityId: EntityId, owner: PlayerId, queue: OrderQueue): Unit =
      val (minerals, gas) = buildRefund(currentOrders(entityId).buildsMissingFrom(queue), rules)
      if minerals != 0 || gas != 0 then
        pendingBalances = creditRefund(state, owner, pendingBalances, minerals, gas)
      pendingOrders = pendingOrders.updated(entityId.value, queue)
      deltas += WorldDelta.SetOrderQueue(entityId, queue)
    end setOrders

    // A worker at work on a building, unless it was halted earlier this tick.
    def isLocked(entityId: EntityId): Boolean =
      state.isConstructing(entityId) && currentOrders(entityId).current.exists(_.tag == UnitOrder.ConstructTag)
    end isLocked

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
                    else if p.order.tag != UnitOrder.BuildTag && p.order.tag != UnitOrder.ConstructTag then
                      val targetPosOpt: Option[Vec2] = rallyTargetPosition(p.order, state)
                      deltas += WorldDelta.SetRallyPoint(entityId, targetPosOpt, Vector(p.order), p.queued)
                      events += GameEvent.OrderIssued(entityId, p.order, p.queued)
                else if p.order.tag == UnitOrder.BuildTag then
                  // Accepting it would let a player collect refunds for buildings that were never paid for.
                  events += GameEvent.CommandRejected(cmd.playerId, "Buildings are placed with PlaceBuilding")
                else if isLocked(entityId) && !p.queued then ()
                else if p.order.tag == UnitOrder.ConstructTag && base.spec.isWorker &&
                  !state.isPausedConstruction(cmd.playerId, p.order.asInstanceOf[UnitOrder.Construct].buildingId)
                then events += GameEvent.CommandRejected(cmd.playerId, s"Nothing to construct for ${entityId.value}")
                else if p.order.tag == UnitOrder.ConstructTag && base.spec.isWorker &&
                  !ConstructionPhase
                    .siteOf(p.order, state, rules)
                    .exists(canReachSite(state, rules, base, currentOrders(entityId), p.queued, _))
                then
                  state.underConstruction
                    .get(p.order.asInstanceOf[UnitOrder.Construct].buildingId.value)
                    .foreach(site => events += GameEvent.SiteUnreachable(cmd.playerId, site.anchor, refused = true))
                else if p.order.tag == UnitOrder.GatherTag then
                  val gather: UnitOrder.Gather = p.order.asInstanceOf[UnitOrder.Gather]
                  val canGather: Boolean =
                    base.spec.isWorker && state.isHarvestableBy(cmd.playerId, gather.resourceId)
                  val waitsItsTurn: Boolean =
                    p.queued && currentHarvester(entityId).isEmpty && !currentOrders(entityId).isEmpty
                  if canGather && waitsItsTurn then
                    setOrders(entityId, base.owner, currentOrders(entityId).enqueue(gather))
                    events += GameEvent.OrderIssued(entityId, gather, queued = true)
                  else if canGather then
                    if !currentOrders(entityId).isEmpty then setOrders(entityId, base.owner, OrderQueue.Empty)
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
                  val existing: OrderQueue = currentOrders(entityId)
                  val effectiveOrder: UnitOrder =
                    resolveIssuedOrder(p.order, base, existing, p.queued, state, rules)
                  val updated: OrderQueue =
                    if p.queued then existing.enqueue(effectiveOrder) else existing.replace(effectiveOrder)
                  setOrders(entityId, base.owner, updated)
                  events += GameEvent.OrderIssued(entityId, effectiveOrder, p.queued)
              case _ =>
                events += GameEvent.CommandRejected(cmd.playerId, s"Cannot order entity ${entityId.value}")

        case CommandPayload.StopUnitsTag =>
          val p: CommandPayload.StopUnits = cmd.payload.asInstanceOf[CommandPayload.StopUnits]
          p.entityIds.foreach: entityId =>
            state.entityOf(entityId) match
              case Some(base) if base.owner == cmd.playerId && isLocked(entityId) => ()
              case Some(base) if base.owner == cmd.playerId =>
                if state.producers.contains(entityId.value) then
                  deltas += WorldDelta.SetRallyPoint(entityId, None, Vector.empty, queued = false)
                if currentHarvester(entityId).isDefined then setHarvester(entityId, None)
                setOrders(entityId, base.owner, OrderQueue.Empty)
                events += GameEvent.OrderIssued(entityId, UnitOrder.Stop, queued = false)
              case _ =>
                events += GameEvent.CommandRejected(cmd.playerId, s"Cannot stop entity ${entityId.value}")

        case CommandPayload.ReturnCargoTag =>
          val p: CommandPayload.ReturnCargo = cmd.payload.asInstanceOf[CommandPayload.ReturnCargo]
          p.entityIds.foreach: entityId =>
            state.entityOf(entityId) match
              case Some(base) if base.owner == cmd.playerId && isLocked(entityId) => ()
              case Some(base) if base.owner == cmd.playerId && state.dropoffs.contains(cmd.playerId.value) =>
                state.cargo.get(entityId.value).foreach: cargo =>
                  if !currentOrders(entityId).isEmpty then setOrders(entityId, base.owner, OrderQueue.Empty)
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

        case CommandPayload.HaltConstructionTag =>
          val p: CommandPayload.HaltConstruction = cmd.payload.asInstanceOf[CommandPayload.HaltConstruction]
          p.entityIds.foreach: entityId =>
            state.entityOf(entityId) match
              case Some(base) if base.owner == cmd.playerId =>
                if isLocked(entityId) then
                  setOrders(entityId, base.owner, OrderQueue.Empty)
                  events += GameEvent.OrderIssued(entityId, UnitOrder.Stop, queued = false)
              case _ =>
                events += GameEvent.CommandRejected(cmd.playerId, s"Cannot halt entity ${entityId.value}")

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
          val isHarvesting: Boolean = currentHarvester(p.workerId).isDefined
          // The orders of a harvesting worker are its trips between node and base, so there is nothing to wait for.
          val keepsOrders: Boolean = p.queued && !isHarvesting
          val before: OrderQueue = currentOrders(p.workerId)
          val kept: OrderQueue = if keepsOrders then before else OrderQueue.Empty
          val refund: (Int, Int) = buildRefund(before.buildsMissingFrom(kept), rules)
          val build: UnitOrder.Build = UnitOrder.Build(p.buildingKind, p.anchor)
          if isLocked(p.workerId) && !p.queued then
            events += GameEvent.CommandRejected(cmd.playerId, s"Worker ${p.workerId.value} is constructing")
          else if kept.orders.contains(build) then
            events += GameEvent.PlacementBlocked(cmd.playerId, p.anchor, refused = true)
          else
            acceptedBuilding(state, cmd.playerId, p, kept, rules, pendingBalances, refund, events).foreach: spec =>
              if isHarvesting then setHarvester(p.workerId, None)
              if !keepsOrders && !before.isEmpty then setOrders(p.workerId, cmd.playerId, kept)
              setOrders(p.workerId, cmd.playerId, kept.enqueue(build))
              deltas += WorldDelta.SpendResources(cmd.playerId, spec.mineralCost, spec.gasCost)
              pendingBalances =
                creditRefund(state, cmd.playerId, pendingBalances, -spec.mineralCost, -spec.gasCost)
              events += GameEvent.OrderIssued(p.workerId, build, p.queued)

        case CommandPayload.DebugDealDamageTag =>
          val p: CommandPayload.DebugDealDamage = cmd.payload.asInstanceOf[CommandPayload.DebugDealDamage]
          deltas += WorldDelta.DealDamage(p.target, p.amount, cmd.playerId)

        case other =>
          throw IllegalStateException(s"Unhandled CommandPayload tag: $other")

    (deltas.result(), events.result())
  end runNonEmpty

  private def resolveIssuedOrder(
    order: UnitOrder,
    unit: EntityBase,
    existing: OrderQueue,
    queued: Boolean,
    state: GameState,
    rules: GameRules,
  ): UnitOrder =
    def snapTarget(pos: Vec2): Vec2 =
      if unit.spec.layer == MovementLayer.Ground then rules.map.snapToWalkable(pos) else pos
    end snapTarget
    (order.tag: @switch) match
      case UnitOrder.MoveToTag =>
        val raw: Vec2 = order.asInstanceOf[UnitOrder.MoveTo].target
        val snapped: Vec2 = snapTarget(raw)
        if snapped == raw then order else UnitOrder.MoveTo(snapped)
      case UnitOrder.AttackMoveTag =>
        val raw: Vec2 = order.asInstanceOf[UnitOrder.AttackMove].target
        val snapped: Vec2 = snapTarget(raw)
        if snapped == raw then order else UnitOrder.AttackMove(snapped)
      case UnitOrder.PatrolTag =>
        val patrol: UnitOrder.Patrol = order.asInstanceOf[UnitOrder.Patrol]
        val snappedTarget: Vec2 = snapTarget(patrol.target)
        val origin: Vec2 = patrol.returnPoint.getOrElse:
          if queued then
            existing.orders.lastOption.flatMap(rallyTargetPosition(_, state)).getOrElse(unit.transform.position)
          else unit.transform.position
        UnitOrder.Patrol(snappedTarget, Some(origin))
      case UnitOrder.ConstructTag =>
        // Only workers can build, so other units in the group just go there.
        if unit.spec.isWorker then order
        else rallyTargetPosition(order, state).fold(UnitOrder.Stop)(pos => UnitOrder.MoveTo(snapTarget(pos)))
      case _ => order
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
      case UnitOrder.ConstructTag =>
        state.entityOf(order.asInstanceOf[UnitOrder.Construct].buildingId).map(_.transform.position)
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

  /** The full price `(minerals, gas)` of buildings that were paid for but never started. */
  private def buildRefund(builds: Vector[UnitOrder.Build], rules: GameRules): (Int, Int) =
    if builds.isEmpty then (0, 0)
    else
      val specs: Vector[UnitSpec] = builds.flatMap(build => rules.specOf(build.buildingKind))
      (specs.map(_.mineralCost).sum, specs.map(_.gasCost).sum)
  end buildRefund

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

  /** The spec of the building to place, or `None` after reporting why it cannot be placed. `refund` is what the worker
    * gets back for buildings it will no longer start, which can be spent on this one, and `kept` are the orders it
    * carries out first.
    */
  private def acceptedBuilding(
    state: GameState,
    playerId: PlayerId,
    command: CommandPayload.PlaceBuilding,
    kept: OrderQueue,
    rules: GameRules,
    pendingBalances: IntMap[PendingBalance],
    refund: (Int, Int),
    events: scala.collection.mutable.Builder[GameEvent, Vector[GameEvent]],
  ): Option[UnitSpec] =
    (state.entityOf(command.workerId), rules.specOf(command.buildingKind), state.playerOf(playerId)) match
      case (Some(worker), Some(spec), Some(player))
          if worker.owner == playerId && worker.spec.isWorker && spec.isBuilding =>
        val missingPrereq: Option[UnitKindId] =
          spec.prerequisites.find(req => !state.hasCompletedBuilding(playerId, req))
        val balance: PendingBalance =
          pendingBalances.getOrElse(playerId.value, PendingBalance(player.minerals, player.gas))
        val problem: Option[GameEvent] =
          if missingPrereq.isDefined then Some(GameEvent.TechPrerequisiteMissing(playerId, missingPrereq.get))
          else if balance.minerals + refund._1 < spec.mineralCost then
            Some(GameEvent.InsufficientResources(playerId, ResourceKind.Minerals))
          else if balance.gas + refund._2 < spec.gasCost then
            Some(GameEvent.InsufficientResources(playerId, ResourceKind.Gas))
          else if !PlayerKnowledge.canPlace(state, rules.map, spec, command.anchor, playerId) then
            Some(GameEvent.PlacementBlocked(playerId, command.anchor, refused = true))
          else if !canReachSite(
              state,
              rules,
              worker,
              kept,
              command.queued,
              ConstructionPhase.Site(command.anchor, spec.footprintTiles),
            )
          then Some(GameEvent.SiteUnreachable(playerId, command.anchor, refused = true))
          else None
        problem.foreach(events += _)
        Option.when(problem.isEmpty)(spec)
      case _ =>
        events += GameEvent.CommandRejected(
          playerId,
          s"Cannot place building ${command.buildingKind.value} with worker ${command.workerId.value}",
        )
        None
  end acceptedBuilding

  /** Whether the worker knows a way to the site, from where its earlier orders leave it when `queued`. */
  private def canReachSite(
    state: GameState,
    rules: GameRules,
    worker: EntityBase,
    orders: OrderQueue,
    queued: Boolean,
    site: ConstructionPhase.Site,
  ): Boolean =
    val lastStop: Option[Vec2] =
      if !queued then None
      else
        orders.orders.lastOption.flatMap: order =>
          (order.tag: @switch) match
            case UnitOrder.BuildTag     => ConstructionPhase.siteOf(order, state, rules).map(_.center)
            case UnitOrder.ConstructTag => None
            case _                      => rallyTargetPosition(order, state)
    val from: Vec2 = lastStop.getOrElse(worker.transform.position)
    PlayerKnowledge.canReach(state, rules.map, worker.owner, from, site)
  end canReachSite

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

/** What one player sees, and the enemy buildings they have seen so far. */
final case class PlayerVision(grid: VisionGrid, rememberedBuildings: IntMap[RememberedBuilding])

object VisionPhase:

  def runForPlayer(playerId: PlayerId, state: GameState, rules: GameRules): PlayerVision =
    val grid: VisionGrid = VisionGrid.update(
      previous = state.fogOfWar.get(playerId.value),
      map = rules.map,
      owner = playerId,
      entities = state.entities,
    )
    PlayerVision(grid, PlayerKnowledge.updateMemory(state, playerId, grid))
  end runForPlayer

  /** Combines the results of `runForPlayer`, keyed by player. */
  def merge(visions: Vector[(Int, PlayerVision)]): WorldDelta =
    WorldDelta.SetFogOfWar(
      grids = IntMap.from(visions.map((id, vision) => id -> vision.grid)),
      rememberedBuildings = IntMap.from(visions.map((id, vision) => id -> vision.rememberedBuildings)),
    )
  end merge

  def run(state: GameState, rules: GameRules): (Vector[WorldDelta], Vector[GameEvent]) =
    val visions: Vector[(Int, PlayerVision)] =
      state.players.keysIterator.map(rawId => rawId -> runForPlayer(PlayerId(rawId), state, rules)).toVector
    (Vector(merge(visions)), Vector.empty)
  end run

end VisionPhase
