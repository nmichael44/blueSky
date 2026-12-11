package bluesky.core.sim

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.{ EntityBase, EntityId, GameRules, GameState, OrderQueue, PlayerId, PlayerState, Transform, UnitKindId, Vitals }

object Reducer:

  def applyDeltas(
    initialState: GameState,
    deltas: Vector[WorldDelta],
    rules: GameRules,
  ): (GameState, Vector[GameEvent]) =
    val eventsBuilder = Vector.newBuilder[GameEvent]
    val finalState: GameState =
      deltas.foldLeft(initialState): (state, delta) =>
        val (nextState, emitted) = applyDelta(state, delta, rules)
        eventsBuilder ++= emitted
        nextState
    (finalState, eventsBuilder.result())
  end applyDeltas

  private def applyDelta(
    state: GameState,
    delta: WorldDelta,
    rules: GameRules,
  ): (GameState, Vector[GameEvent]) =
    delta match
      case WorldDelta.SpawnEntity(kind, owner, position) =>
        spawnEntity(state, kind, owner, position, rules)

      case WorldDelta.SetOrderQueue(entityId, queue) =>
        if state.entities.contains(entityId.value) then
          (state.copy(orders = state.orders.updated(entityId.value, queue)), Vector.empty)
        else (state, Vector.empty)

      case WorldDelta.BatchUpdateMovement(transforms, velocities, orders) =>
        val updatedEntities =
          transforms.foldLeft(state.entities):
            case (acc, (key, newTransform)) =>
              acc.get(key) match
                case Some(base) => acc.updated(key, base.copy(transform = newTransform))
                case None       => acc
        val updatedVelocities =
          velocities.foldLeft(state.velocities):
            case (acc, (key, newVel)) =>
              if state.entities.contains(key) then acc.updated(key, newVel) else acc
        val updatedOrders =
          orders.foldLeft(state.orders):
            case (acc, (key, newQueue)) =>
              if state.entities.contains(key) then acc.updated(key, newQueue) else acc
        (
          state.copy(
            entities = updatedEntities,
            velocities = updatedVelocities,
            orders = updatedOrders,
          ),
          Vector.empty,
        )

      case WorldDelta.DealDamage(target, amount) =>
        state.vitals.get(target.value) match
          case Some(currentVitals) =>
            val updated: Vitals = currentVitals.applyDamage(amount)
            (state.copy(vitals = state.vitals.updated(target.value, updated)), Vector.empty)
          case None =>
            (state, Vector.empty)

      case WorldDelta.DestroyEntity(entityId) =>
        destroyEntity(state, entityId, rules)

      case WorldDelta.SetSpatialGrid(grid) =>
        (state.copy(spatialGrid = grid), Vector.empty)

      case WorldDelta.AdvanceTick =>
        (state.copy(tick = state.tick.next), Vector.empty)
  end applyDelta

  private def spawnEntity(
    state: GameState,
    kind: UnitKindId,
    owner: PlayerId,
    position: Vec2,
    rules: GameRules,
  ): (GameState, Vector[GameEvent]) =
    rules.specOf(kind) match
      case None =>
        val rejection: GameEvent = GameEvent.CommandRejected(owner, s"Unknown unit kind: ${kind.value}")
        (state, Vector(rejection))

      case Some(spec) =>
        val entityId: EntityId = state.nextEntityId
        val key: Int = entityId.value
        val base: EntityBase = EntityBase(
          kind = kind,
          owner = owner,
          transform = Transform(position = position, facing = Fixed.Zero, radius = spec.radius),
        )
        val updatedPlayers = updatePlayerSupply(state, owner, spec.supplyCost)
        val nextState: GameState = state.copy(
          nextEntityId = entityId.next,
          players = updatedPlayers,
          entities = state.entities.updated(key, base),
          vitals = state.vitals.updated(key, Vitals(hp = spec.maxHp, maxHp = spec.maxHp)),
          velocities = state.velocities.updated(key, Vec2.Zero),
          orders = state.orders.updated(key, OrderQueue.Empty),
        )
        val event: GameEvent = GameEvent.EntitySpawned(entityId, kind, owner, position)
        (nextState, Vector(event))
  end spawnEntity

  private def destroyEntity(
    state: GameState,
    entityId: EntityId,
    rules: GameRules,
  ): (GameState, Vector[GameEvent]) =
    val key: Int = entityId.value
    state.entities.get(key) match
      case None =>
        (state, Vector.empty)

      case Some(base) =>
        val supplyRefund: Int = rules.specOf(base.kind).map(spec => -spec.supplyCost).getOrElse(ZeroSupply)
        val updatedPlayers = updatePlayerSupply(state, base.owner, supplyRefund)
        val nextState: GameState = state.copy(
          players = updatedPlayers,
          entities = state.entities - key,
          vitals = state.vitals - key,
          velocities = state.velocities - key,
          orders = state.orders - key,
        )
        val event: GameEvent = GameEvent.EntityDestroyed(entityId, base.owner, base.transform.position)
        (nextState, Vector(event))
  end destroyEntity

  private inline val ZeroSupply = 0

  private def updatePlayerSupply(
    state: GameState,
    owner: PlayerId,
    supplyDelta: Int,
  ): scala.collection.immutable.IntMap[PlayerState] =
    state.players.get(owner.value) match
      case Some(player) => state.players.updated(owner.value, player.addSupplyUsed(supplyDelta))
      case None         => state.players
  end updatePlayerSupply

end Reducer
