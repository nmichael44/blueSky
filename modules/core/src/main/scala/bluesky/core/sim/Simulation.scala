package bluesky.core.sim

import bluesky.core.model.{ EntityId, GameRules, GameState, OrderQueue, Tick, UnitOrder }
import bluesky.core.world.SpatialGrid

object Simulation:

  type Phase = (GameState, GameRules) => (Vector[WorldDelta], Vector[GameEvent])

  private val RegisteredPhases: List[Phase] = List(
    MovementPhase.run,
    ResolutionPhase.run,
    SpatialPhase.run,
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

    val afterPhases: GameState =
      RegisteredPhases.foldLeft(afterCommands): (currentState, phase) =>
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

  def run(
    state: GameState,
    commands: Vector[PlayerCommand],
    rules: GameRules,
  ): (Vector[WorldDelta], Vector[GameEvent]) =
    val ordered: Vector[PlayerCommand] =
      commands.zipWithIndex
        .sortBy((cmd, idx) => (cmd.playerId.value, idx))
        .map(_._1)

    val deltas = Vector.newBuilder[WorldDelta]
    val events = Vector.newBuilder[GameEvent]

    ordered.foreach: cmd =>
      cmd.payload match
        case CommandPayload.SpawnUnit(kind, pos) =>
          deltas += WorldDelta.SpawnEntity(kind, cmd.playerId, pos)

        case CommandPayload.IssueOrder(entityIds, order, queued) =>
          entityIds.foreach: entityId =>
            state.entityOf(entityId) match
              case Some(base) if base.owner == cmd.playerId =>
                val existing: OrderQueue = state.orders.getOrElse(entityId.value, OrderQueue.Empty)
                val updated: OrderQueue = if queued then existing.enqueue(order) else existing.replace(order)
                deltas += WorldDelta.SetOrderQueue(entityId, updated)
                events += GameEvent.OrderIssued(entityId, order, queued)
              case _ =>
                events += GameEvent.CommandRejected(cmd.playerId, s"Cannot order entity ${entityId.value}")

        case CommandPayload.StopUnits(entityIds) =>
          entityIds.foreach: entityId =>
            state.entityOf(entityId) match
              case Some(base) if base.owner == cmd.playerId =>
                deltas += WorldDelta.SetOrderQueue(entityId, OrderQueue.Empty)
                events += GameEvent.OrderIssued(entityId, UnitOrder.Stop, queued = false)
              case _ =>
                events += GameEvent.CommandRejected(cmd.playerId, s"Cannot stop entity ${entityId.value}")

        case CommandPayload.DebugDealDamage(target, amount) =>
          deltas += WorldDelta.DealDamage(target, amount)

    (deltas.result(), events.result())
  end run

end CommandPhase

object ResolutionPhase:

  def run(
    state: GameState,
    rules: GameRules,
  ): (Vector[WorldDelta], Vector[GameEvent]) =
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
