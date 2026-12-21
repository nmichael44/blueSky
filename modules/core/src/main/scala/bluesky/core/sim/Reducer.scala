package bluesky.core.sim

import bluesky.core.math.{ DeterministicRng, Fixed, Vec2 }
import bluesky.core.model.*
import bluesky.core.world.{ FlowFieldCache, SpatialGrid, StaticMap, VisionGrid }
import scala.annotation.switch
import scala.collection.immutable.{ BitSet, IntMap }
import scala.collection.mutable.Builder

object Reducer:
  private inline val ZeroSupply = 0
  private inline val ZeroAmount = 0
  private inline val OneStep = 1

  def applyDeltas(
    initialState: GameState,
    deltas: Vector[WorldDelta],
    rules: GameRules,
  ): (GameState, Vector[GameEvent]) =
    if deltas.isEmpty then (initialState, Vector.empty)
    else if deltas.length == 1 then
      val single: WorldDelta = deltas(0)
      (single.tag: @switch) match
        case WorldDelta.TagBatchUpdateMovement =>
          val d: WorldDelta.BatchUpdateMovement = single.asInstanceOf[WorldDelta.BatchUpdateMovement]
          if d.transforms.isEmpty && d.velocities.isEmpty && d.orders.isEmpty then (initialState, Vector.empty)
          else
            val updatedEntities: IntMap[EntityBase] = applyTransformBatch(initialState.entities, d.transforms)
            val updatedVelocities: IntMap[Vec2] =
              applyVelocityBatch(initialState.velocities, updatedEntities, d.velocities)
            val updatedOrders: IntMap[OrderQueue] = applyOrderBatch(initialState.orders, updatedEntities, d.orders)
            (
              initialState.copy(
                entities = updatedEntities,
                velocities = updatedVelocities,
                orders = updatedOrders,
              ),
              Vector.empty,
            )
        case WorldDelta.TagSetSpatialGrid =>
          (initialState.copy(spatialGrid = single.asInstanceOf[WorldDelta.SetSpatialGrid].grid), Vector.empty)
        case WorldDelta.TagSetFogOfWar =>
          (initialState.copy(fogOfWar = single.asInstanceOf[WorldDelta.SetFogOfWar].grids), Vector.empty)
        case WorldDelta.TagAdvanceTick =>
          (initialState.copy(tick = initialState.tick.next), Vector.empty)
        case WorldDelta.TagSetFlowFieldCache =>
          (
            initialState.copy(flowFieldCache = single.asInstanceOf[WorldDelta.SetFlowFieldCache].cache),
            Vector.empty,
          )
        case WorldDelta.TagBatchUpdateProjectiles =>
          (
            initialState.copy(projectiles = single.asInstanceOf[WorldDelta.BatchUpdateProjectiles].projectiles),
            Vector.empty,
          )
        case _ =>
          applyBatch(initialState, deltas, rules)
    else applyBatch(initialState, deltas, rules)
  end applyDeltas

  private def applyBatch(
    initialState: GameState,
    deltas: Vector[WorldDelta],
    rules: GameRules,
  ): (GameState, Vector[GameEvent]) =
    val acc: StateAccumulator = StateAccumulator(initialState)
    var idx: Int = 0
    val len: Int = deltas.length
    while idx < len do
      acc.applyDelta(deltas(idx), rules)
      idx += 1
    (acc.toGameState(initialState), acc.resultEvents)
  end applyBatch

  /** Local-only accumulator inside `applyDeltas` so each phase allocates at most one `GameState`. */
  private final class StateAccumulator(initial: GameState):
    private var tick: Tick = initial.tick
    private val rng: DeterministicRng = initial.rng
    private var nextEntityId: EntityId = initial.nextEntityId
    private var obstacleVersion: Int = initial.obstacleVersion
    private var players: IntMap[PlayerState] = initial.players
    private var entities: IntMap[EntityBase] = initial.entities
    private var vitals: IntMap[Vitals] = initial.vitals
    private var velocities: IntMap[Vec2] = initial.velocities
    private var orders: IntMap[OrderQueue] = initial.orders
    private var combat: IntMap[CombatState] = initial.combat
    private var projectiles: IntMap[Projectile] = initial.projectiles
    private var resources: IntMap[ResourceNode] = initial.resources
    private var harvesters: IntMap[HarvesterState] = initial.harvesters
    private var producers: IntMap[ProductionQueue] = initial.producers
    private var underConstruction: IntMap[ConstructionState] = initial.underConstruction
    private var dynamicBlocked: BitSet = initial.dynamicBlocked
    private var spatialGrid: SpatialGrid = initial.spatialGrid
    private var fogOfWar: IntMap[VisionGrid] = initial.fogOfWar
    private var winner: Option[PlayerId] = initial.winner
    private var flowFieldCache: FlowFieldCache = initial.flowFieldCache
    private var mutated: Boolean = false
    private var events: Builder[GameEvent, Vector[GameEvent]] | Null = null

    def toGameState(original: GameState): GameState =
      if !mutated then original
      else
        GameState(
          tick = tick,
          rng = rng,
          nextEntityId = nextEntityId,
          obstacleVersion = obstacleVersion,
          players = players,
          entities = entities,
          vitals = vitals,
          velocities = velocities,
          orders = orders,
          combat = combat,
          projectiles = projectiles,
          resources = resources,
          harvesters = harvesters,
          producers = producers,
          underConstruction = underConstruction,
          dynamicBlocked = dynamicBlocked,
          spatialGrid = spatialGrid,
          fogOfWar = fogOfWar,
          winner = winner,
          flowFieldCache = flowFieldCache,
        )
    end toGameState

    def resultEvents: Vector[GameEvent] =
      val b: Builder[GameEvent, Vector[GameEvent]] | Null = events
      if b eq null then Vector.empty else b.result()
    end resultEvents

    private def emit(event: GameEvent): Unit =
      val existing: Builder[GameEvent, Vector[GameEvent]] | Null = events
      if existing eq null then
        val fresh: Builder[GameEvent, Vector[GameEvent]] = Vector.newBuilder[GameEvent]
        fresh += event
        events = fresh
      else existing += event
    end emit

    def applyDelta(delta: WorldDelta, rules: GameRules): Unit =
      (delta.tag: @switch) match
        case WorldDelta.TagSpawnEntity =>
          val d: WorldDelta.SpawnEntity = delta.asInstanceOf[WorldDelta.SpawnEntity]
          spawnEntity(d.kind, d.owner, d.position, d.initialOrders, rules)

        case WorldDelta.TagSpawnResource =>
          val d: WorldDelta.SpawnResource = delta.asInstanceOf[WorldDelta.SpawnResource]
          val entityId: EntityId = nextEntityId
          val key: Int = entityId.value
          val base: EntityBase = EntityBase(
            spec = UnitSpec.Resource,
            owner = PlayerId.Neutral,
            transform = Transform(position = d.position, facing = Fixed.Zero, radius = UnitSpec.Resource.radius),
          )
          nextEntityId = entityId.next
          entities = entities.updated(key, base)
          resources = resources.updated(key, ResourceNode(d.kind, d.amount))
          mutated = true
          emit(GameEvent.EntitySpawned(entityId, UnitSpec.Resource.kind, PlayerId.Neutral, d.position))

        case WorldDelta.TagSetOrderQueue =>
          val d: WorldDelta.SetOrderQueue = delta.asInstanceOf[WorldDelta.SetOrderQueue]
          if entities.contains(d.entityId.value) then
            orders = orders.updated(d.entityId.value, d.queue)
            mutated = true

        case WorldDelta.TagBatchUpdateMovement =>
          val d: WorldDelta.BatchUpdateMovement = delta.asInstanceOf[WorldDelta.BatchUpdateMovement]
          if d.transforms.nonEmpty then
            entities = applyTransformBatch(entities, d.transforms)
            mutated = true
          if d.velocities.nonEmpty then
            velocities = applyVelocityBatch(velocities, entities, d.velocities)
            mutated = true
          if d.orders.nonEmpty then
            orders = applyOrderBatch(orders, entities, d.orders)
            mutated = true

        case WorldDelta.TagSetCombatState =>
          val d: WorldDelta.SetCombatState = delta.asInstanceOf[WorldDelta.SetCombatState]
          if entities.contains(d.entityId.value) then
            combat = combat.updated(d.entityId.value, d.state)
            mutated = true

        case WorldDelta.TagSpawnProjectile =>
          val d: WorldDelta.SpawnProjectile = delta.asInstanceOf[WorldDelta.SpawnProjectile]
          val projId: EntityId = nextEntityId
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
          nextEntityId = projId.next
          projectiles = projectiles.updated(projId.value, projectile)
          mutated = true

        case WorldDelta.TagBatchUpdateProjectiles =>
          val d: WorldDelta.BatchUpdateProjectiles = delta.asInstanceOf[WorldDelta.BatchUpdateProjectiles]
          projectiles = d.projectiles
          mutated = true

        case WorldDelta.TagSpendResources =>
          val d: WorldDelta.SpendResources = delta.asInstanceOf[WorldDelta.SpendResources]
          updatePlayer(d.playerId, _.addResources(-d.minerals, -d.gas))

        case WorldDelta.TagAddResources =>
          val d: WorldDelta.AddResources = delta.asInstanceOf[WorldDelta.AddResources]
          updatePlayer(d.playerId, _.addResources(d.minerals, d.gas))

        case WorldDelta.TagStartBuilding =>
          val d: WorldDelta.StartBuilding = delta.asInstanceOf[WorldDelta.StartBuilding]
          startBuilding(d.kind, d.owner, d.anchor, d.builderId, rules)

        case WorldDelta.TagSetConstructionState =>
          val d: WorldDelta.SetConstructionState = delta.asInstanceOf[WorldDelta.SetConstructionState]
          val key: Int = d.buildingId.value
          d.state match
            case Some(construction) =>
              underConstruction = underConstruction.updated(key, construction)
              mutated = true
            case None =>
              completeBuilding(d.buildingId)

        case WorldDelta.TagSetProductionQueue =>
          val d: WorldDelta.SetProductionQueue = delta.asInstanceOf[WorldDelta.SetProductionQueue]
          if entities.contains(d.buildingId.value) then
            producers = producers.updated(d.buildingId.value, d.queue)
            mutated = true

        case WorldDelta.TagEnqueueProduction =>
          val d: WorldDelta.EnqueueProduction = delta.asInstanceOf[WorldDelta.EnqueueProduction]
          producers.get(d.buildingId.value) match
            case Some(existing) =>
              producers = producers.updated(d.buildingId.value, existing.enqueue(d.item))
              mutated = true
            case None => ()

        case WorldDelta.TagSetRallyPoint =>
          val d: WorldDelta.SetRallyPoint = delta.asInstanceOf[WorldDelta.SetRallyPoint]
          producers.get(d.buildingId.value) match
            case Some(existing) =>
              val updated: ProductionQueue =
                if d.queued then
                  existing.withRally(existing.rallyPoint.orElse(d.rallyPoint), existing.rallyOrders ++ d.orders)
                else
                  existing.withRally(d.rallyPoint, d.orders)
              producers = producers.updated(d.buildingId.value, updated)
              mutated = true
            case None => ()

        case WorldDelta.TagSetHarvesterState =>
          val d: WorldDelta.SetHarvesterState = delta.asInstanceOf[WorldDelta.SetHarvesterState]
          val key: Int = d.workerId.value
          d.state match
            case Some(harvester) if entities.contains(key) =>
              harvesters = harvesters.updated(key, harvester)
              mutated = true
            case _ =>
              if harvesters.contains(key) then
                harvesters = harvesters - key
                mutated = true

        case WorldDelta.TagDepleteResource =>
          val d: WorldDelta.DepleteResource = delta.asInstanceOf[WorldDelta.DepleteResource]
          val key: Int = d.resourceId.value
          resources.get(key) match
            case Some(node) =>
              val (_, updatedNode) = node.extract(d.amount)
              if updatedNode.isDepleted then
                entities = entities - key
                resources = resources - key
              else
                resources = resources.updated(key, updatedNode)
              mutated = true
            case None => ()

        case WorldDelta.TagDealDamage =>
          val d: WorldDelta.DealDamage = delta.asInstanceOf[WorldDelta.DealDamage]
          vitals.get(d.target.value) match
            case Some(currentVitals) =>
              vitals = vitals.updated(d.target.value, currentVitals.applyDamage(d.amount))
              mutated = true
            case None => ()

        case WorldDelta.TagDestroyEntity =>
          val d: WorldDelta.DestroyEntity = delta.asInstanceOf[WorldDelta.DestroyEntity]
          destroyEntity(d.entityId, rules)

        case WorldDelta.TagSetSpatialGrid =>
          val d: WorldDelta.SetSpatialGrid = delta.asInstanceOf[WorldDelta.SetSpatialGrid]
          spatialGrid = d.grid
          mutated = true

        case WorldDelta.TagSetFogOfWar =>
          val d: WorldDelta.SetFogOfWar = delta.asInstanceOf[WorldDelta.SetFogOfWar]
          fogOfWar = d.grids
          mutated = true

        case WorldDelta.TagSetFlowFieldCache =>
          val d: WorldDelta.SetFlowFieldCache = delta.asInstanceOf[WorldDelta.SetFlowFieldCache]
          flowFieldCache = d.cache
          mutated = true

        case WorldDelta.TagSetWinner =>
          val d: WorldDelta.SetWinner = delta.asInstanceOf[WorldDelta.SetWinner]
          if winner.isEmpty then
            winner = Some(d.winner)
            mutated = true
            emit(GameEvent.MatchWon(d.winner))

        case WorldDelta.TagAdvanceTick =>
          tick = tick.next
          mutated = true

        case other =>
          throw IllegalStateException(s"Unhandled WorldDelta tag: $other")
    end applyDelta

    private def spawnEntity(
      kind: UnitKindId,
      owner: PlayerId,
      position: Vec2,
      initialOrders: OrderQueue,
      rules: GameRules,
    ): Unit =
      rules.specOf(kind) match
        case None =>
          emit(GameEvent.CommandRejected(owner, s"Unknown unit kind: ${kind.value}"))

        case Some(spec) =>
          val entityId: EntityId = nextEntityId
          val key: Int = entityId.value
          val spawnPosition: Vec2 =
            if spec.isBuilding then
              val anchor: TileCoord = buildingAnchorFromCenter(position, spec.footprintTiles)
              dynamicBlocked = markFootprint(dynamicBlocked, rules.map, anchor, spec.footprintTiles)
              obstacleVersion += OneStep
              flowFieldCache = FlowFieldCache.Empty
              footprintCenter(anchor, spec.footprintTiles)
            else position
          val base: EntityBase = EntityBase(
            spec = spec,
            owner = owner,
            transform = Transform(position = spawnPosition, facing = Fixed.Zero, radius = spec.radius),
          )
          updatePlayer(owner, p => p.addSupplyUsed(spec.supplyCost).addSupplyCap(spec.supplyProvided))
          if spec.trainableKinds.nonEmpty then
            producers = producers.updated(key, ProductionQueue.Empty)
          val effectiveOrders: OrderQueue =
            if spec.isBuilding || initialOrders.isEmpty then OrderQueue.Empty
            else
              initialOrders.current match
                case Some(gather: UnitOrder.Gather)
                    if spec.isWorker && resources.contains(gather.resourceId.value) =>
                  val harvester: HarvesterState = HarvesterState(
                    resourceId = gather.resourceId,
                    dropoffId = None,
                    carryingKind = None,
                    carryingAmount = ZeroAmount,
                    stage = HarvestStage.MovingToResource,
                  )
                  harvesters = harvesters.updated(key, harvester)
                  entities.get(gather.resourceId.value) match
                    case Some(resBase) => OrderQueue(Vector(UnitOrder.MoveTo(resBase.transform.position)))
                    case None          => OrderQueue.Empty
                case _ =>
                  var prevPos: Vec2 = spawnPosition
                  val resolved: Vector[UnitOrder] = initialOrders.orders.flatMap: order =>
                    (order.tag: @switch) match
                      case UnitOrder.TagGather =>
                        val resId: EntityId = order.asInstanceOf[UnitOrder.Gather].resourceId
                        entities.get(resId.value).map: resBase =>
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
                  OrderQueue(resolved)
          nextEntityId = entityId.next
          entities = entities.updated(key, base)
          vitals = vitals.updated(key, Vitals(hp = spec.maxHp, maxHp = spec.maxHp))
          velocities = velocities.updated(key, Vec2.Zero)
          orders = orders.updated(key, effectiveOrders)
          mutated = true
          emit(GameEvent.EntitySpawned(entityId, kind, owner, spawnPosition))
    end spawnEntity

    private def startBuilding(
      kind: UnitKindId,
      owner: PlayerId,
      anchor: TileCoord,
      builderId: Option[EntityId],
      rules: GameRules,
    ): Unit =
      rules.specOf(kind) match
        case Some(spec) if spec.isBuilding =>
          if !canPlaceFootprint(dynamicBlocked, rules.map, anchor, spec.footprintTiles) then
            emit(GameEvent.PlacementBlocked(owner, anchor))
          else
            val entityId: EntityId = nextEntityId
            val key: Int = entityId.value
            val centerPos: Vec2 = footprintCenter(anchor, spec.footprintTiles)
            val base: EntityBase = EntityBase(
              spec = spec,
              owner = owner,
              transform = Transform(position = centerPos, facing = Fixed.Zero, radius = spec.radius),
            )
            nextEntityId = entityId.next
            obstacleVersion += OneStep
            entities = entities.updated(key, base)
            vitals = vitals.updated(key, Vitals(hp = spec.maxHp, maxHp = spec.maxHp))
            velocities = velocities.updated(key, Vec2.Zero)
            orders = orders.updated(key, OrderQueue.Empty)
            dynamicBlocked = markFootprint(dynamicBlocked, rules.map, anchor, spec.footprintTiles)
            flowFieldCache = FlowFieldCache.Empty
            mutated = true
            emit(GameEvent.BuildingStarted(entityId, kind, owner, anchor))
            if spec.buildTicks <= ZeroAmount then
              completeBuilding(entityId)
            else
              val construction: ConstructionState = ConstructionState(
                ticksRemaining = spec.buildTicks,
                totalTicks = spec.buildTicks,
                anchor = anchor,
                builderId = builderId,
              )
              underConstruction = underConstruction.updated(key, construction)
        case _ =>
          emit(GameEvent.CommandRejected(owner, s"Not a building kind: ${kind.value}"))
    end startBuilding

    private def completeBuilding(buildingId: EntityId): Unit =
      val key: Int = buildingId.value
      entities.get(key) match
        case Some(base) =>
          val spec: UnitSpec = base.spec
          updatePlayer(base.owner, _.addSupplyCap(spec.supplyProvided))
          if spec.trainableKinds.nonEmpty then
            producers = producers.updated(key, ProductionQueue.Empty)
          underConstruction = underConstruction - key
          mutated = true
          emit(GameEvent.BuildingCompleted(buildingId, base.kind, base.owner))
        case None =>
          if underConstruction.contains(key) then
            underConstruction = underConstruction - key
            mutated = true
    end completeBuilding

    private def destroyEntity(entityId: EntityId, rules: GameRules): Unit =
      val key: Int = entityId.value
      entities.get(key) match
        case None => ()

        case Some(base) =>
          val spec: UnitSpec = base.spec
          val supplyRefund: Int = -spec.supplyCost
          val supplyCapLoss: Int =
            if !underConstruction.contains(key) then -spec.supplyProvided
            else ZeroSupply
          updatePlayer(base.owner, p => p.addSupplyUsed(supplyRefund).addSupplyCap(supplyCapLoss))
          if spec.isBuilding then
            val anchor: TileCoord = buildingAnchorFromCenter(base.transform.position, spec.footprintTiles)
            dynamicBlocked = clearFootprint(dynamicBlocked, rules.map, anchor, spec.footprintTiles)
            obstacleVersion += OneStep
            flowFieldCache = FlowFieldCache.Empty
          entities = entities - key
          vitals = vitals - key
          velocities = velocities - key
          orders = orders - key
          combat = combat - key
          resources = resources - key
          harvesters = harvesters - key
          producers = producers - key
          underConstruction = underConstruction - key
          mutated = true
          emit(GameEvent.EntityDestroyed(entityId, base.owner, base.transform.position))
    end destroyEntity

    private def updatePlayer(owner: PlayerId, f: PlayerState => PlayerState): Unit =
      players.get(owner.value) match
        case Some(player) =>
          players = players.updated(owner.value, f(player))
          mutated = true
        case None => ()
    end updatePlayer

  end StateAccumulator

  private def applyTransformBatch(
    entities: IntMap[EntityBase],
    transforms: Vector[(Int, Transform)],
  ): IntMap[EntityBase] =
    if transforms.isEmpty then entities
    else
      transforms.foldLeft(entities):
        case (acc, (key, newTransform)) =>
          acc.get(key) match
            case Some(base) => acc.updated(key, base.copy(transform = newTransform))
            case None       => acc
  end applyTransformBatch

  private def applyVelocityBatch(
    velocities: IntMap[Vec2],
    entities: IntMap[EntityBase],
    updates: Vector[(Int, Vec2)],
  ): IntMap[Vec2] =
    if updates.isEmpty then velocities
    else
      updates.foldLeft(velocities):
        case (acc, (key, newVel)) =>
          if entities.contains(key) then acc.updated(key, newVel) else acc
  end applyVelocityBatch

  private def applyOrderBatch(
    orders: IntMap[OrderQueue],
    entities: IntMap[EntityBase],
    updates: Vector[(Int, OrderQueue)],
  ): IntMap[OrderQueue] =
    if updates.isEmpty then orders
    else
      updates.foldLeft(orders):
        case (acc, (key, newQueue)) =>
          if entities.contains(key) then acc.updated(key, newQueue) else acc
  end applyOrderBatch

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
