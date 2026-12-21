package bluesky.core.sim

import bluesky.core.math.Vec2
import bluesky.core.model.*
import bluesky.core.world.{ SpatialGrid, VisionGrid }
import scala.annotation.switch
import scala.collection.immutable.IntMap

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
    var pendingBalances: IntMap[PendingBalance] = IntMap.empty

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
                      carryingKind = None,
                      carryingAmount = 0,
                      stage = HarvestStage.MovingToResource,
                      dropoffVersion = 0,
                    )
                    deltas += WorldDelta.SetHarvesterState(entityId, Some(harvester))
                    events += GameEvent.OrderIssued(entityId, p.order, queued = false)
                  else
                    events += GameEvent.CommandRejected(cmd.playerId, s"Cannot gather with entity ${entityId.value}")
                else
                  if !p.queued && state.harvesters.contains(entityId.value) then
                    deltas += WorldDelta.SetHarvesterState(entityId, None)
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
                if state.harvesters.contains(entityId.value) then
                  deltas += WorldDelta.SetHarvesterState(entityId, None)
                pendingOrders = pendingOrders.updated(entityId.value, OrderQueue.Empty)
                deltas += WorldDelta.SetOrderQueue(entityId, OrderQueue.Empty)
                events += GameEvent.OrderIssued(entityId, UnitOrder.Stop, queued = false)
              case _ =>
                events += GameEvent.CommandRejected(cmd.playerId, s"Cannot stop entity ${entityId.value}")

        case CommandPayload.TrainUnitTag =>
          val p: CommandPayload.TrainUnit = cmd.payload.asInstanceOf[CommandPayload.TrainUnit]
          pendingBalances =
            handleTrainUnit(state, cmd.playerId, p.buildingId, p.unitKind, rules, pendingBalances, deltas, events)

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

  private def handleTrainUnit(
    state: GameState,
    playerId: PlayerId,
    buildingId: EntityId,
    unitKind: UnitKindId,
    rules: GameRules,
    pendingBalances: IntMap[PendingBalance],
    deltas: scala.collection.mutable.Builder[WorldDelta, Vector[WorldDelta]],
    events: scala.collection.mutable.Builder[GameEvent, Vector[GameEvent]],
  ): IntMap[PendingBalance] =
    (
      state.entityOf(buildingId),
      state.producers.get(buildingId.value),
      rules.specOf(unitKind),
      state.playerOf(playerId),
    ) match
      case (Some(building), Some(queue), Some(unitSpec), Some(player))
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
          pendingBalances
        else if missingPrereq.isDefined then
          events += GameEvent.TechPrerequisiteMissing(playerId, missingPrereq.get)
          pendingBalances
        else if availMinerals < unitSpec.mineralCost then
          events += GameEvent.InsufficientResources(playerId, ResourceKind.Minerals)
          pendingBalances
        else if availGas < unitSpec.gasCost then
          events += GameEvent.InsufficientResources(playerId, ResourceKind.Gas)
          pendingBalances
        else
          val item: ProductionItem = ProductionItem(
            unitKind = unitKind,
            ticksRemaining = math.max(1, unitSpec.buildTicks),
            totalTicks = math.max(1, unitSpec.buildTicks),
          )
          deltas += WorldDelta.SpendResources(playerId, unitSpec.mineralCost, unitSpec.gasCost)
          deltas += WorldDelta.EnqueueProduction(buildingId, item)
          pendingBalances.updated(
            playerId.value,
            PendingBalance(availMinerals - unitSpec.mineralCost, availGas - unitSpec.gasCost),
          )
      case _ =>
        events += GameEvent.CommandRejected(
          playerId,
          s"Cannot train unit ${unitKind.value} at building ${buildingId.value}",
        )
        pendingBalances
  end handleTrainUnit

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
  private inline val MinPlayersForVictory = 2
  private val EmptyResult: (Vector[WorldDelta], Vector[GameEvent]) = (Vector.empty, Vector.empty)

  def run(
    state: GameState,
    rules: GameRules,
  ): (Vector[WorldDelta], Vector[GameEvent]) =
    if !state.vitals.exists((_, vitals) => !vitals.isAlive) then EmptyResult
    else
      // `IntMap` iterates in strict ascending key order, so DestroyEntity deltas are already sorted.
      val deadIds: Vector[Int] =
        state.vitals.iterator
          .collect:
            case (id, vitals) if !vitals.isAlive => id
          .toVector
      val deaths: Vector[WorldDelta] = deadIds.map(id => WorldDelta.DestroyEntity(EntityId(id)))

      val winnerOpt: Option[PlayerId] =
        if state.winner.isEmpty && state.players.size >= MinPlayersForVictory then
          findWinner(state, deadIds)
        else None

      val deltas: Vector[WorldDelta] =
        winnerOpt.fold(deaths)(winner => deaths :+ WorldDelta.SetWinner(winner))
      (deltas, Vector.empty)
  end run

  /** Returns the sole surviving player when building destruction leaves exactly one player with buildings. */
  private def findWinner(state: GameState, deadIds: Vector[Int]): Option[PlayerId] =
    val deadBuildingsByPlayer: IntMap[Int] =
      deadIds.foldLeft(IntMap.empty[Int]): (acc, id) =>
        state.entities.get(id) match
          case Some(base) if base.spec.isBuilding && !base.owner.isNeutral =>
            val key: Int = base.owner.value
            acc.updated(key, acc.getOrElse(key, 0) + 1)
          case _ => acc

    if deadBuildingsByPlayer.isEmpty then None
    else
      val survivors: Vector[PlayerId] =
        state.players.valuesIterator
          .collect:
            case player if player.buildingCount - deadBuildingsByPlayer.getOrElse(player.id.value, 0) > 0 =>
              player.id
          .toVector
      if survivors.size == 1 then survivors.headOption else None
  end findWinner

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
