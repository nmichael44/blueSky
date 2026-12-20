package bluesky.core.sim

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.*
import bluesky.core.world.{ FlowFieldCache, StaticMap }
import scala.annotation.switch
import scala.collection.immutable.{ BitSet, IntMap }

object Reducer:
  private inline val ZeroSupply = 0
  private inline val ZeroAmount = 0
  private inline val OneStep = 1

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
    (delta.tag: @switch) match
      case WorldDelta.TagSpawnEntity =>
        val d: WorldDelta.SpawnEntity = delta.asInstanceOf[WorldDelta.SpawnEntity]
        spawnEntity(state, d.kind, d.owner, d.position, d.initialOrders, rules)

      case WorldDelta.TagSpawnResource =>
        val d: WorldDelta.SpawnResource = delta.asInstanceOf[WorldDelta.SpawnResource]
        val entityId: EntityId = state.nextEntityId
        val key: Int = entityId.value
        val base: EntityBase = EntityBase(
          spec = UnitSpec.Resource,
          owner = PlayerId.Neutral,
          transform = Transform(position = d.position, facing = Fixed.Zero, radius = UnitSpec.Resource.radius),
        )
        val nextState: GameState = state.copy(
          nextEntityId = entityId.next,
          entities = state.entities.updated(key, base),
          resources = state.resources.updated(key, ResourceNode(d.kind, d.amount)),
        )
        (nextState, Vector(GameEvent.EntitySpawned(entityId, UnitSpec.Resource.kind, PlayerId.Neutral, d.position)))

      case WorldDelta.TagSetOrderQueue =>
        val d: WorldDelta.SetOrderQueue = delta.asInstanceOf[WorldDelta.SetOrderQueue]
        if state.entities.contains(d.entityId.value) then
          (state.copy(orders = state.orders.updated(d.entityId.value, d.queue)), Vector.empty)
        else (state, Vector.empty)

      case WorldDelta.TagBatchUpdateMovement =>
        val d: WorldDelta.BatchUpdateMovement = delta.asInstanceOf[WorldDelta.BatchUpdateMovement]
        val updatedEntities: IntMap[EntityBase] =
          if d.transforms.isEmpty then state.entities
          else
            d.transforms.foldLeft(state.entities):
              case (acc, (key, newTransform)) =>
                acc.get(key) match
                  case Some(base) => acc.updated(key, base.copy(transform = newTransform))
                  case None       => acc
        val updatedVelocities: IntMap[Vec2] =
          if d.velocities.isEmpty then state.velocities
          else
            d.velocities.foldLeft(state.velocities):
              case (acc, (key, newVel)) =>
                if state.entities.contains(key) then acc.updated(key, newVel) else acc
        val updatedOrders: IntMap[OrderQueue] =
          if d.orders.isEmpty then state.orders
          else
            d.orders.foldLeft(state.orders):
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

      case WorldDelta.TagSetCombatState =>
        val d: WorldDelta.SetCombatState = delta.asInstanceOf[WorldDelta.SetCombatState]
        if state.entities.contains(d.entityId.value) then
          (state.copy(combat = state.combat.updated(d.entityId.value, d.state)), Vector.empty)
        else (state, Vector.empty)

      case WorldDelta.TagSpawnProjectile =>
        val d: WorldDelta.SpawnProjectile = delta.asInstanceOf[WorldDelta.SpawnProjectile]
        val projId: EntityId = state.nextEntityId
        val projectile: Projectile = Projectile(
          id = projId,
          owner = d.owner,
          position = d.startPos,
          targetPos = d.targetPos,
          targetId = d.targetId,
          speed = d.speed,
          damage = d.damage,
          splashRadius = d.splashRadius,
        )
        (
          state.copy(
            nextEntityId = projId.next,
            projectiles = state.projectiles.updated(projId.value, projectile),
          ),
          Vector.empty,
        )

      case WorldDelta.TagBatchUpdateProjectiles =>
        val d: WorldDelta.BatchUpdateProjectiles = delta.asInstanceOf[WorldDelta.BatchUpdateProjectiles]
        (state.copy(projectiles = d.projectiles), Vector.empty)

      case WorldDelta.TagSpendResources =>
        val d: WorldDelta.SpendResources = delta.asInstanceOf[WorldDelta.SpendResources]
        (updatePlayer(state, d.playerId, _.addResources(-d.minerals, -d.gas)), Vector.empty)

      case WorldDelta.TagAddResources =>
        val d: WorldDelta.AddResources = delta.asInstanceOf[WorldDelta.AddResources]
        (updatePlayer(state, d.playerId, _.addResources(d.minerals, d.gas)), Vector.empty)

      case WorldDelta.TagStartBuilding =>
        val d: WorldDelta.StartBuilding = delta.asInstanceOf[WorldDelta.StartBuilding]
        startBuilding(state, d.kind, d.owner, d.anchor, d.builderId, rules)

      case WorldDelta.TagSetConstructionState =>
        val d: WorldDelta.SetConstructionState = delta.asInstanceOf[WorldDelta.SetConstructionState]
        val key: Int = d.buildingId.value
        d.state match
          case Some(construction) =>
            (state.copy(underConstruction = state.underConstruction.updated(key, construction)), Vector.empty)
          case None =>
            completeBuilding(state, d.buildingId, rules)

      case WorldDelta.TagSetProductionQueue =>
        val d: WorldDelta.SetProductionQueue = delta.asInstanceOf[WorldDelta.SetProductionQueue]
        if state.entities.contains(d.buildingId.value) then
          (state.copy(producers = state.producers.updated(d.buildingId.value, d.queue)), Vector.empty)
        else (state, Vector.empty)

      case WorldDelta.TagEnqueueProduction =>
        val d: WorldDelta.EnqueueProduction = delta.asInstanceOf[WorldDelta.EnqueueProduction]
        state.producers.get(d.buildingId.value) match
          case Some(existing) =>
            (
              state.copy(producers = state.producers.updated(d.buildingId.value, existing.enqueue(d.item))),
              Vector.empty,
            )
          case None =>
            (state, Vector.empty)

      case WorldDelta.TagSetRallyPoint =>
        val d: WorldDelta.SetRallyPoint = delta.asInstanceOf[WorldDelta.SetRallyPoint]
        state.producers.get(d.buildingId.value) match
          case Some(existing) =>
            val updated: ProductionQueue =
              if d.queued then
                existing.withRally(existing.rallyPoint.orElse(d.rallyPoint), existing.rallyOrders ++ d.orders)
              else
                existing.withRally(d.rallyPoint, d.orders)
            (state.copy(producers = state.producers.updated(d.buildingId.value, updated)), Vector.empty)
          case None =>
            (state, Vector.empty)

      case WorldDelta.TagSetHarvesterState =>
        val d: WorldDelta.SetHarvesterState = delta.asInstanceOf[WorldDelta.SetHarvesterState]
        val key: Int = d.workerId.value
        d.state match
          case Some(harvester) if state.entities.contains(key) =>
            (state.copy(harvesters = state.harvesters.updated(key, harvester)), Vector.empty)
          case _ =>
            (state.copy(harvesters = state.harvesters - key), Vector.empty)

      case WorldDelta.TagDepleteResource =>
        val d: WorldDelta.DepleteResource = delta.asInstanceOf[WorldDelta.DepleteResource]
        val key: Int = d.resourceId.value
        state.resources.get(key) match
          case Some(node) =>
            val (_, updatedNode) = node.extract(d.amount)
            if updatedNode.isDepleted then
              (state.copy(entities = state.entities - key, resources = state.resources - key), Vector.empty)
            else
              (state.copy(resources = state.resources.updated(key, updatedNode)), Vector.empty)
          case None =>
            (state, Vector.empty)

      case WorldDelta.TagDealDamage =>
        val d: WorldDelta.DealDamage = delta.asInstanceOf[WorldDelta.DealDamage]
        state.vitals.get(d.target.value) match
          case Some(currentVitals) =>
            val updated: Vitals = currentVitals.applyDamage(d.amount)
            (state.copy(vitals = state.vitals.updated(d.target.value, updated)), Vector.empty)
          case None =>
            (state, Vector.empty)

      case WorldDelta.TagDestroyEntity =>
        val d: WorldDelta.DestroyEntity = delta.asInstanceOf[WorldDelta.DestroyEntity]
        destroyEntity(state, d.entityId, rules)

      case WorldDelta.TagSetSpatialGrid =>
        val d: WorldDelta.SetSpatialGrid = delta.asInstanceOf[WorldDelta.SetSpatialGrid]
        (state.copy(spatialGrid = d.grid), Vector.empty)

      case WorldDelta.TagSetFogOfWar =>
        val d: WorldDelta.SetFogOfWar = delta.asInstanceOf[WorldDelta.SetFogOfWar]
        (state.copy(fogOfWar = d.grids), Vector.empty)

      case WorldDelta.TagSetFlowFieldCache =>
        val d: WorldDelta.SetFlowFieldCache = delta.asInstanceOf[WorldDelta.SetFlowFieldCache]
        (state.copy(flowFieldCache = d.cache), Vector.empty)

      case WorldDelta.TagSetWinner =>
        val d: WorldDelta.SetWinner = delta.asInstanceOf[WorldDelta.SetWinner]
        if state.winner.isEmpty then (state.copy(winner = Some(d.winner)), Vector(GameEvent.MatchWon(d.winner)))
        else (state, Vector.empty)

      case WorldDelta.TagAdvanceTick =>
        (state.copy(tick = state.tick.next), Vector.empty)

      case other =>
        throw IllegalStateException(s"Unhandled WorldDelta tag: $other")
  end applyDelta

  private def spawnEntity(
    state: GameState,
    kind: UnitKindId,
    owner: PlayerId,
    position: Vec2,
    initialOrders: OrderQueue,
    rules: GameRules,
  ): (GameState, Vector[GameEvent]) =
    rules.specOf(kind) match
      case None =>
        val rejection: GameEvent = GameEvent.CommandRejected(owner, s"Unknown unit kind: ${kind.value}")
        (state, Vector(rejection))

      case Some(spec) =>
        val entityId: EntityId = state.nextEntityId
        val key: Int = entityId.value
        val (spawnPosition, updatedBlocked, updatedObstacleVer, updatedCache) =
          if spec.isBuilding then
            val anchor: TileCoord = buildingAnchorFromCenter(position, spec.footprintTiles)
            (
              footprintCenter(anchor, spec.footprintTiles),
              markFootprint(state.dynamicBlocked, rules.map, anchor, spec.footprintTiles),
              state.obstacleVersion + OneStep,
              FlowFieldCache.Empty,
            )
          else
            (position, state.dynamicBlocked, state.obstacleVersion, state.flowFieldCache)
        val base: EntityBase = EntityBase(
          spec = spec,
          owner = owner,
          transform = Transform(position = spawnPosition, facing = Fixed.Zero, radius = spec.radius),
        )
        val updatedPlayers: IntMap[PlayerState] =
          updatePlayer(state, owner, p => p.addSupplyUsed(spec.supplyCost).addSupplyCap(spec.supplyProvided)).players
        val updatedProducers: IntMap[ProductionQueue] =
          if spec.trainableKinds.nonEmpty then state.producers.updated(key, ProductionQueue.Empty)
          else state.producers
        val updatedDropoffs: IntMap[IntMap[EntityBase]] =
          if spec.isDropoff then addDropoff(state.dropoffs, owner, key, base)
          else state.dropoffs
        val (effectiveOrders, updatedHarvesters) =
          if spec.isBuilding || initialOrders.isEmpty then
            (OrderQueue.Empty, state.harvesters)
          else
            initialOrders.current match
              case Some(gather: UnitOrder.Gather)
                  if spec.isWorker && state.resources.contains(gather.resourceId.value) =>
                val harvester: HarvesterState = HarvesterState(
                  resourceId = gather.resourceId,
                  dropoffId = None,
                  carryingKind = None,
                  carryingAmount = ZeroAmount,
                  stage = HarvestStage.MovingToResource,
                )
                val moveOrders: OrderQueue = state.entityOf(gather.resourceId) match
                  case Some(resBase) => OrderQueue(Vector(UnitOrder.MoveTo(resBase.transform.position)))
                  case None          => OrderQueue.Empty
                (moveOrders, state.harvesters.updated(key, harvester))
              case _ =>
                var prevPos: Vec2 = spawnPosition
                val resolved: Vector[UnitOrder] = initialOrders.orders.flatMap: order =>
                  (order.tag: @switch) match
                    case UnitOrder.TagGather =>
                      val resId: EntityId = order.asInstanceOf[UnitOrder.Gather].resourceId
                      state.entityOf(resId).map: resBase =>
                        prevPos = resBase.transform.position
                        UnitOrder.MoveTo(resBase.transform.position)
                    case UnitOrder.TagPatrol =>
                      val patrol: UnitOrder.Patrol = order.asInstanceOf[UnitOrder.Patrol]
                      val origin: Vec2 = patrol.returnPoint.getOrElse(prevPos)
                      prevPos = patrol.target
                      Some(UnitOrder.Patrol(patrol.target, Some(origin)))
                    case UnitOrder.TagMoveTo =>
                      prevPos = order.asInstanceOf[UnitOrder.MoveTo].target
                      Some(order)
                    case UnitOrder.TagAttackMove =>
                      prevPos = order.asInstanceOf[UnitOrder.AttackMove].target
                      Some(order)
                    case _ =>
                      Some(order)
                (OrderQueue(resolved), state.harvesters)
        val nextState: GameState = state.copy(
          nextEntityId = entityId.next,
          obstacleVersion = updatedObstacleVer,
          players = updatedPlayers,
          entities = state.entities.updated(key, base),
          vitals = state.vitals.updated(key, Vitals(hp = spec.maxHp, maxHp = spec.maxHp)),
          velocities = state.velocities.updated(key, Vec2.Zero),
          orders = state.orders.updated(key, effectiveOrders),
          harvesters = updatedHarvesters,
          producers = updatedProducers,
          dropoffs = updatedDropoffs,
          dynamicBlocked = updatedBlocked,
          flowFieldCache = updatedCache,
        )
        val event: GameEvent = GameEvent.EntitySpawned(entityId, kind, owner, spawnPosition)
        (nextState, Vector(event))
  end spawnEntity

  private def startBuilding(
    state: GameState,
    kind: UnitKindId,
    owner: PlayerId,
    anchor: TileCoord,
    builderId: Option[EntityId],
    rules: GameRules,
  ): (GameState, Vector[GameEvent]) =
    rules.specOf(kind) match
      case Some(spec) if spec.isBuilding =>
        if !canPlaceFootprint(state.dynamicBlocked, rules.map, anchor, spec.footprintTiles) then
          (state, Vector(GameEvent.PlacementBlocked(owner, anchor)))
        else
          val entityId: EntityId = state.nextEntityId
          val key: Int = entityId.value
          val centerPos: Vec2 = footprintCenter(anchor, spec.footprintTiles)
          val base: EntityBase = EntityBase(
            spec = spec,
            owner = owner,
            transform = Transform(position = centerPos, facing = Fixed.Zero, radius = spec.radius),
          )
          val updatedBlocked: BitSet = markFootprint(state.dynamicBlocked, rules.map, anchor, spec.footprintTiles)
          val baseNext: GameState = state.copy(
            nextEntityId = entityId.next,
            obstacleVersion = state.obstacleVersion + OneStep,
            entities = state.entities.updated(key, base),
            vitals = state.vitals.updated(key, Vitals(hp = spec.maxHp, maxHp = spec.maxHp)),
            velocities = state.velocities.updated(key, Vec2.Zero),
            orders = state.orders.updated(key, OrderQueue.Empty),
            dynamicBlocked = updatedBlocked,
            flowFieldCache = FlowFieldCache.Empty,
          )
          val startedEvent: GameEvent = GameEvent.BuildingStarted(entityId, kind, owner, anchor)
          if spec.buildTicks <= ZeroAmount then
            val (completedState, completedEvents) = completeBuilding(baseNext, entityId, rules)
            (completedState, startedEvent +: completedEvents)
          else
            val construction: ConstructionState = ConstructionState(
              ticksRemaining = spec.buildTicks,
              totalTicks = spec.buildTicks,
              anchor = anchor,
              builderId = builderId,
            )
            (
              baseNext.copy(underConstruction = baseNext.underConstruction.updated(key, construction)),
              Vector(startedEvent),
            )
      case _ =>
        (state, Vector(GameEvent.CommandRejected(owner, s"Not a building kind: ${kind.value}")))
  end startBuilding

  private def completeBuilding(
    state: GameState,
    buildingId: EntityId,
    rules: GameRules,
  ): (GameState, Vector[GameEvent]) =
    val key: Int = buildingId.value
    state.entities.get(key) match
      case Some(base) =>
        val spec: UnitSpec = base.spec
        val supplyGain: Int = spec.supplyProvided
        val updatedPlayers: IntMap[PlayerState] = updatePlayer(state, base.owner, _.addSupplyCap(supplyGain)).players
        val updatedProducers: IntMap[ProductionQueue] =
          if spec.trainableKinds.nonEmpty then state.producers.updated(key, ProductionQueue.Empty)
          else state.producers
        val updatedDropoffs: IntMap[IntMap[EntityBase]] =
          if spec.isDropoff then addDropoff(state.dropoffs, base.owner, key, base)
          else state.dropoffs
        val nextState: GameState = state.copy(
          players = updatedPlayers,
          producers = updatedProducers,
          underConstruction = state.underConstruction - key,
          dropoffs = updatedDropoffs,
        )
        (nextState, Vector(GameEvent.BuildingCompleted(buildingId, base.kind, base.owner)))
      case None =>
        (state.copy(underConstruction = state.underConstruction - key), Vector.empty)
  end completeBuilding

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
        val spec: UnitSpec = base.spec
        val supplyRefund: Int = -spec.supplyCost
        val supplyCapLoss: Int =
          if !state.underConstruction.contains(key) then -spec.supplyProvided
          else ZeroSupply
        val updatedPlayers: IntMap[PlayerState] =
          updatePlayer(state, base.owner, p => p.addSupplyUsed(supplyRefund).addSupplyCap(supplyCapLoss)).players
        val (updatedBlocked, updatedObstacleVer, updatedCache) =
          if spec.isBuilding then
            val anchor: TileCoord = buildingAnchorFromCenter(base.transform.position, spec.footprintTiles)
            (
              clearFootprint(state.dynamicBlocked, rules.map, anchor, spec.footprintTiles),
              state.obstacleVersion + OneStep,
              FlowFieldCache.Empty,
            )
          else (state.dynamicBlocked, state.obstacleVersion, state.flowFieldCache)
        val updatedDropoffs: IntMap[IntMap[EntityBase]] =
          if spec.isDropoff && !state.underConstruction.contains(key) then
            removeDropoff(state.dropoffs, base.owner, key)
          else state.dropoffs
        val nextState: GameState = state.copy(
          obstacleVersion = updatedObstacleVer,
          players = updatedPlayers,
          entities = state.entities - key,
          vitals = state.vitals - key,
          velocities = state.velocities - key,
          orders = state.orders - key,
          combat = state.combat - key,
          resources = state.resources - key,
          harvesters = state.harvesters - key,
          producers = state.producers - key,
          underConstruction = state.underConstruction - key,
          dropoffs = updatedDropoffs,
          dynamicBlocked = updatedBlocked,
          flowFieldCache = updatedCache,
        )
        val event: GameEvent = GameEvent.EntityDestroyed(entityId, base.owner, base.transform.position)
        (nextState, Vector(event))
  end destroyEntity

  private def addDropoff(
    dropoffs: IntMap[IntMap[EntityBase]],
    owner: PlayerId,
    key: Int,
    base: EntityBase,
  ): IntMap[IntMap[EntityBase]] =
    val ownerKey: Int = owner.value
    val existing: IntMap[EntityBase] = dropoffs.getOrElse(ownerKey, IntMap.empty)
    dropoffs.updated(ownerKey, existing.updated(key, base))
  end addDropoff

  private def removeDropoff(
    dropoffs: IntMap[IntMap[EntityBase]],
    owner: PlayerId,
    key: Int,
  ): IntMap[IntMap[EntityBase]] =
    val ownerKey: Int = owner.value
    dropoffs.get(ownerKey) match
      case Some(existing) =>
        val remaining: IntMap[EntityBase] = existing - key
        if remaining.isEmpty then dropoffs - ownerKey
        else dropoffs.updated(ownerKey, remaining)
      case None =>
        dropoffs
  end removeDropoff

  private def updatePlayer(
    state: GameState,
    owner: PlayerId,
    f: PlayerState => PlayerState,
  ): GameState =
    state.players.get(owner.value) match
      case Some(player) => state.copy(players = state.players.updated(owner.value, f(player)))
      case None         => state
  end updatePlayer

  def canPlaceFootprint(
    dynamicBlocked: BitSet,
    map: StaticMap,
    anchor: TileCoord,
    footprint: Int,
  ): Boolean =
    var dy: Int = ZeroAmount
    var valid: Boolean = true
    while dy < footprint && valid do
      var dx: Int = ZeroAmount
      while dx < footprint && valid do
        val tx: Int = anchor.x + dx
        val ty: Int = anchor.y + dy
        valid = map.isBuildable(tx, ty) && !dynamicBlocked.contains(map.indexOf(tx, ty))
        dx += OneStep
      dy += OneStep
    valid
  end canPlaceFootprint

  private def markFootprint(blocked: BitSet, map: StaticMap, anchor: TileCoord, footprint: Int): BitSet =
    var acc: BitSet = blocked
    var dy: Int = ZeroAmount
    while dy < footprint do
      var dx: Int = ZeroAmount
      while dx < footprint do
        val tx: Int = anchor.x + dx
        val ty: Int = anchor.y + dy
        if map.inBounds(tx, ty) then acc = acc + map.indexOf(tx, ty)
        dx += OneStep
      dy += OneStep
    acc
  end markFootprint

  private def clearFootprint(blocked: BitSet, map: StaticMap, anchor: TileCoord, footprint: Int): BitSet =
    var acc: BitSet = blocked
    var dy: Int = ZeroAmount
    while dy < footprint do
      var dx: Int = ZeroAmount
      while dx < footprint do
        val tx: Int = anchor.x + dx
        val ty: Int = anchor.y + dy
        if map.inBounds(tx, ty) then acc = acc - map.indexOf(tx, ty)
        dx += OneStep
      dy += OneStep
    acc
  end clearFootprint

  private def footprintCenter(anchor: TileCoord, footprint: Int): Vec2 =
    val halfSpan: Fixed = Fixed.fromRatio(footprint.toLong, 2L)
    Vec2(Fixed.fromInt(anchor.x) + halfSpan, Fixed.fromInt(anchor.y) + halfSpan)
  end footprintCenter

  private[sim] def buildingAnchorFromCenter(center: Vec2, footprint: Int): TileCoord =
    val halfSpan: Fixed = Fixed.fromRatio(footprint.toLong, 2L)
    TileCoord((center.x - halfSpan).roundInt, (center.y - halfSpan).roundInt)
  end buildingAnchorFromCenter

end Reducer
