package bluesky.core.sim

import bluesky.core.math.{ DeterministicRng, Fixed, Vec2 }
import bluesky.core.model.*
import bluesky.core.util.{ IntPairs, VectorConcat }
import bluesky.core.util.IntMapOps.*
import bluesky.core.world.{ FlowFieldCache, SpatialGrid, StaticMap, VisionGrid }
import scala.annotation.switch
import scala.collection.immutable.{ BitSet, IntMap }
import scala.collection.mutable

object Reducer:
  private inline val MinPlayersForVictory = 2
  // A single update copies the way down to its entry, and a rebuild copies the whole table. So a rebuild takes at least
  // this many updates and entries to pay off, and one update for this many entries.
  private inline val MinBulkSize = 32
  private inline val EntriesPerBulkUpdate = 4

  def applyDeltas(
    initialState: GameState,
    deltas: Vector[WorldDelta],
    rules: GameRules,
  ): (GameState, Vector[GameEvent]) =
    (deltas.length: @switch) match
      case 0 => (initialState, Vector.empty)
      case 1 => applySingleDelta(initialState, deltas(0), rules)
      case _ => applyBatch(initialState, deltas, rules)
  end applyDeltas

  private def applySingleDelta(
    initialState: GameState,
    single: WorldDelta,
    rules: GameRules,
  ): (GameState, Vector[GameEvent]) =
    (single.tag: @switch) match
      case WorldDelta.BatchUpdateMovementTag =>
        val d: WorldDelta.BatchUpdateMovement = single.asInstanceOf[WorldDelta.BatchUpdateMovement]
        if d.transforms.isEmpty && d.velocities.isEmpty && d.orders.isEmpty then (initialState, Vector.empty)
        else
          val updatedEntities: IntMap[EntityBase] = applyTransformBatch(initialState.entities, d.transforms)
          val updatedVelocities: IntMap[Vec2] =
            applyComponentBatch(initialState.velocities, updatedEntities, d.velocities)
          val updatedOrders: IntMap[OrderQueue] =
            applyComponentBatch(initialState.orders, updatedEntities, d.orders)
          (
            initialState.copy(
              entities = updatedEntities,
              velocities = updatedVelocities,
              orders = updatedOrders,
            ),
            Vector.empty,
          )
      case WorldDelta.SetSpatialGridTag =>
        (initialState.copy(spatialGrid = single.asInstanceOf[WorldDelta.SetSpatialGrid].grid), Vector.empty)
      case WorldDelta.SetFogOfWarTag =>
        val d: WorldDelta.SetFogOfWar = single.asInstanceOf[WorldDelta.SetFogOfWar]
        (initialState.copy(fogOfWar = d.grids, rememberedBuildings = d.rememberedBuildings), Vector.empty)
      case WorldDelta.AdvanceTickTag =>
        (initialState.copy(tick = initialState.tick.next), Vector.empty)
      case WorldDelta.SetFlowFieldCachesTag =>
        (
          initialState.copy(flowFieldCaches = single.asInstanceOf[WorldDelta.SetFlowFieldCaches].caches),
          Vector.empty,
        )
      case WorldDelta.BatchUpdateProjectilesTag =>
        (
          initialState.copy(projectiles = single.asInstanceOf[WorldDelta.BatchUpdateProjectiles].projectiles),
          Vector.empty,
        )
      case _ =>
        val acc: StateAccumulator = StateAccumulator(initialState, rules)
        acc.applyDelta(single)
        acc.result
  end applySingleDelta

  private def applyBatch(
    initialState: GameState,
    deltas: Vector[WorldDelta],
    rules: GameRules,
  ): (GameState, Vector[GameEvent]) =
    val acc: StateAccumulator = StateAccumulator(initialState, rules)
    deltas.foreach(acc.applyDelta)
    acc.result
  end applyBatch

  /** Local-only accumulator inside `applyDeltas` so each phase allocates at most one `GameState`. */
  private final class StateAccumulator(initial: GameState, rules: GameRules):
    private var tick: Tick = initial.tick
    private val rng: DeterministicRng = initial.rng
    private var nextEntityId: EntityId = initial.nextEntityId
    private var dropoffVersion: Int = initial.dropoffVersion
    private var players: IntMap[PlayerState] = initial.players
    private var entities: IntMap[EntityBase] = initial.entities
    private var vitals: IntMap[Vitals] = initial.vitals
    private var velocities: IntMap[Vec2] = initial.velocities
    private var orders: IntMap[OrderQueue] = initial.orders
    private var combat: IntMap[CombatState] = initial.combat
    private var projectiles: IntMap[Projectile] = initial.projectiles
    private var resources: IntMap[ResourceNode] = initial.resources
    private var harvesters: IntMap[HarvesterState] = initial.harvesters
    private var cargo: IntMap[Cargo] = initial.cargo
    private var producers: IntMap[ProductionQueue] = initial.producers
    private var underConstruction: IntMap[ConstructionState] = initial.underConstruction
    private var dropoffs: IntMap[Vector[EntityId]] = initial.dropoffs
    private var buildings: IntMap[Vector[EntityId]] = initial.buildings
    private var dynamicBlocked: BitSet = initial.dynamicBlocked
    private var spatialGrid: SpatialGrid = initial.spatialGrid
    private var fogOfWar: IntMap[VisionGrid] = initial.fogOfWar
    private var rememberedBuildings: IntMap[IntMap[RememberedBuilding]] = initial.rememberedBuildings
    private var outcome: MatchOutcome = initial.outcome
    private var flowFieldCaches: IntMap[FlowFieldCache] = initial.flowFieldCaches
    private var mutated: Boolean = false
    private var buildingDestroyed: Boolean = false
    private var events: mutable.Builder[GameEvent, Vector[GameEvent]] | Null = null

    def result: (GameState, Vector[GameEvent]) =
      if buildingDestroyed && outcome.isOngoing && players.size >= MinPlayersForVictory then
        checkBuildingElimination()
      val nextState: GameState =
        if !mutated then initial
        else
          GameState(
            tick = tick,
            rng = rng,
            nextEntityId = nextEntityId,
            dropoffVersion = dropoffVersion,
            players = players,
            entities = entities,
            vitals = vitals,
            velocities = velocities,
            orders = orders,
            combat = combat,
            projectiles = projectiles,
            resources = resources,
            harvesters = harvesters,
            cargo = cargo,
            producers = producers,
            underConstruction = underConstruction,
            dropoffs = dropoffs,
            buildings = buildings,
            dynamicBlocked = dynamicBlocked,
            spatialGrid = spatialGrid,
            fogOfWar = fogOfWar,
            rememberedBuildings = rememberedBuildings,
            outcome = outcome,
            flowFieldCaches = flowFieldCaches,
          )
      val b: mutable.Builder[GameEvent, Vector[GameEvent]] | Null = events
      val emitted: Vector[GameEvent] = if b eq null then Vector.empty else b.result()
      (nextState, emitted)
    end result

    /** Ends the match once at most one player still owns a building: a sole survivor wins, and the
      * simultaneous destruction of every remaining player's last building is an explicit `Draw`.
      */
    private def checkBuildingElimination(): Unit =
      var survivingCount: Int = 0
      var soleWinnerId: Int = 0
      val it: Iterator[PlayerState] = players.valuesIterator
      while it.hasNext && survivingCount <= 1 do
        val player: PlayerState = it.next()
        if player.buildingCount > 0 then
          survivingCount += 1
          soleWinnerId = player.id.value
      (survivingCount: @switch) match
        case 0 => endMatch(MatchOutcome.Draw)
        case 1 => endMatch(MatchOutcome.Won(PlayerId(soleWinnerId)))
        case _ => ()
    end checkBuildingElimination

    /** Transitions an `Ongoing` match to a terminal outcome exactly once; later transitions are ignored. */
    private def endMatch(terminal: MatchOutcome): Unit =
      if outcome.isOngoing && terminal.isOver then
        outcome = terminal
        mutated = true
        emit(GameEvent.MatchEnded(terminal))
    end endMatch

    private def emit(event: GameEvent): Unit =
      val existing: mutable.Builder[GameEvent, Vector[GameEvent]] | Null = events
      if existing eq null then
        val fresh: mutable.Builder[GameEvent, Vector[GameEvent]] = Vector.newBuilder[GameEvent]
        fresh += event
        events = fresh
      else existing += event
    end emit

    def applyDelta(delta: WorldDelta): Unit =
      (delta.tag: @switch) match
        case WorldDelta.SpawnEntityTag =>
          val d: WorldDelta.SpawnEntity = delta.asInstanceOf[WorldDelta.SpawnEntity]
          spawnEntity(d.kind, d.owner, d.position, d.initialOrders)

        case WorldDelta.SpawnResourceTag =>
          val d: WorldDelta.SpawnResource = delta.asInstanceOf[WorldDelta.SpawnResource]
          val entityId: EntityId = nextEntityId
          val key: Int = entityId.value
          val position: Vec2 = if d.kind == ResourceKind.Gas then Placement.snapGeyser(d.position) else d.position
          val base: EntityBase = EntityBase(
            spec = UnitSpec.Resource,
            owner = PlayerId.Neutral,
            transform = Transform(position = position, facing = Fixed.Zero, radius = UnitSpec.Resource.radius),
          )
          nextEntityId = entityId.next
          entities = entities.updated(key, base)
          resources = resources.updated(key, ResourceNode(d.kind, d.amount, refineryId = None))
          mutated = true
          emit(GameEvent.EntitySpawned(entityId, UnitSpec.Resource.kind, PlayerId.Neutral, position))

        case WorldDelta.SetOrderQueueTag =>
          val d: WorldDelta.SetOrderQueue = delta.asInstanceOf[WorldDelta.SetOrderQueue]
          entities.get(d.entityId.value).foreach: base =>
            refundDroppedBuilds(d.entityId, base.owner, d.queue)
            orders = orders.updated(d.entityId.value, d.queue)
            mutated = true

        case WorldDelta.BatchUpdateMovementTag =>
          val d: WorldDelta.BatchUpdateMovement = delta.asInstanceOf[WorldDelta.BatchUpdateMovement]
          if d.transforms.nonEmpty then
            entities = applyTransformBatch(entities, d.transforms)
            mutated = true
          if d.velocities.nonEmpty then
            velocities = applyComponentBatch(velocities, entities, d.velocities)
            mutated = true
          if d.orders.nonEmpty then
            orders = applyComponentBatch(orders, entities, d.orders)
            mutated = true

        case WorldDelta.SetCombatStateTag =>
          val d: WorldDelta.SetCombatState = delta.asInstanceOf[WorldDelta.SetCombatState]
          if entities.hasKey(d.entityId.value) then
            combat = combat.updated(d.entityId.value, d.state)
            mutated = true

        case WorldDelta.SpawnProjectileTag =>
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

        case WorldDelta.BatchUpdateProjectilesTag =>
          val d: WorldDelta.BatchUpdateProjectiles = delta.asInstanceOf[WorldDelta.BatchUpdateProjectiles]
          projectiles = d.projectiles
          mutated = true

        case WorldDelta.SpendResourcesTag =>
          val d: WorldDelta.SpendResources = delta.asInstanceOf[WorldDelta.SpendResources]
          updatePlayer(d.playerId, _.addResources(-d.minerals, -d.gas))

        case WorldDelta.AddResourcesTag =>
          val d: WorldDelta.AddResources = delta.asInstanceOf[WorldDelta.AddResources]
          updatePlayer(d.playerId, _.addResources(d.minerals, d.gas))

        case WorldDelta.StartBuildingTag =>
          val d: WorldDelta.StartBuilding = delta.asInstanceOf[WorldDelta.StartBuilding]
          startBuilding(d.kind, d.owner, d.anchor, d.builderId)

        case WorldDelta.SetConstructionStateTag =>
          val d: WorldDelta.SetConstructionState = delta.asInstanceOf[WorldDelta.SetConstructionState]
          val key: Int = d.buildingId.value
          d.state match
            case Some(construction) =>
              underConstruction = underConstruction.updated(key, construction)
              mutated = true
            case None =>
              completeBuilding(d.buildingId)

        case WorldDelta.SetProductionQueueTag =>
          val d: WorldDelta.SetProductionQueue = delta.asInstanceOf[WorldDelta.SetProductionQueue]
          if entities.hasKey(d.buildingId.value) then
            producers = producers.updated(d.buildingId.value, d.queue)
            mutated = true

        case WorldDelta.EnqueueProductionTag =>
          val d: WorldDelta.EnqueueProduction = delta.asInstanceOf[WorldDelta.EnqueueProduction]
          producers.get(d.buildingId.value) match
            case Some(existing) =>
              producers = producers.updated(d.buildingId.value, existing.enqueue(d.item))
              mutated = true
            case None => ()

        case WorldDelta.RemoveProductionItemTag =>
          val d: WorldDelta.RemoveProductionItem = delta.asInstanceOf[WorldDelta.RemoveProductionItem]
          producers.get(d.buildingId.value) match
            case Some(existing) if d.queueIndex >= 0 && d.queueIndex < existing.items.size =>
              producers = producers.updated(d.buildingId.value, existing.removeAt(d.queueIndex))
              mutated = true
            case _ => ()

        case WorldDelta.SetRallyPointTag =>
          val d: WorldDelta.SetRallyPoint = delta.asInstanceOf[WorldDelta.SetRallyPoint]
          producers.get(d.buildingId.value) match
            case Some(existing) =>
              val updated: ProductionQueue =
                if d.queued then
                  existing.withRally(
                    existing.rallyPoint.orElse(d.rallyPoint),
                    VectorConcat.concat(existing.rallyOrders, d.orders),
                  )
                else
                  existing.withRally(d.rallyPoint, d.orders)
              producers = producers.updated(d.buildingId.value, updated)
              mutated = true
            case None => ()

        case WorldDelta.SetHarvesterStateTag =>
          val d: WorldDelta.SetHarvesterState = delta.asInstanceOf[WorldDelta.SetHarvesterState]
          val key: Int = d.workerId.value
          d.state match
            case Some(harvester) if entities.hasKey(key) =>
              harvesters = harvesters.updated(key, harvester)
              mutated = true
            case _ =>
              if harvesters.hasKey(key) then
                harvesters = harvesters - key
                mutated = true

        case WorldDelta.SetCargoTag =>
          val d: WorldDelta.SetCargo = delta.asInstanceOf[WorldDelta.SetCargo]
          val key: Int = d.workerId.value
          d.cargo match
            case Some(carried) if entities.hasKey(key) =>
              cargo = cargo.updated(key, carried)
              mutated = true
            case _ =>
              if cargo.hasKey(key) then
                cargo = cargo - key
                mutated = true

        case WorldDelta.DepleteResourceTag =>
          val d: WorldDelta.DepleteResource = delta.asInstanceOf[WorldDelta.DepleteResource]
          val key: Int = d.resourceId.value
          resources.get(key) match
            case Some(node) =>
              val (_, updatedNode) = node.extract(d.amount)
              if updatedNode.isDepleted then
                entities
                  .get(key)
                  .foreach: base =>
                    emit(GameEvent.ResourceDepleted(d.resourceId, node.kind, d.playerId, base.transform.position))
                entities = entities - key
                resources = resources - key
              else
                resources = resources.updated(key, updatedNode)
              mutated = true
            case None => ()

        case WorldDelta.DealDamageTag =>
          val d: WorldDelta.DealDamage = delta.asInstanceOf[WorldDelta.DealDamage]
          vitals.get(d.target.value) match
            case Some(currentVitals) =>
              vitals = vitals.updated(d.target.value, currentVitals.applyDamage(d.amount))
              mutated = true
              entities
                .get(d.target.value)
                .foreach: base =>
                  emit(GameEvent.EntityDamaged(d.target, base.kind, base.owner, d.attacker, base.transform.position))
            case None => ()

        case WorldDelta.DestroyEntityTag =>
          val d: WorldDelta.DestroyEntity = delta.asInstanceOf[WorldDelta.DestroyEntity]
          destroyEntity(d.entityId)

        case WorldDelta.SetSpatialGridTag =>
          val d: WorldDelta.SetSpatialGrid = delta.asInstanceOf[WorldDelta.SetSpatialGrid]
          spatialGrid = d.grid
          mutated = true

        case WorldDelta.SetFogOfWarTag =>
          val d: WorldDelta.SetFogOfWar = delta.asInstanceOf[WorldDelta.SetFogOfWar]
          fogOfWar = d.grids
          rememberedBuildings = d.rememberedBuildings
          mutated = true

        case WorldDelta.SetFlowFieldCachesTag =>
          val d: WorldDelta.SetFlowFieldCaches = delta.asInstanceOf[WorldDelta.SetFlowFieldCaches]
          flowFieldCaches = d.caches
          mutated = true

        case WorldDelta.SetMatchOutcomeTag =>
          endMatch(delta.asInstanceOf[WorldDelta.SetMatchOutcome].outcome)

        case WorldDelta.AdvanceTickTag =>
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
              buildings = addOwned(buildings, owner, entityId)
              if spec.isRefinery then attachRefinery(entityId, anchor, spec.footprintTiles)
              footprintCenter(anchor, spec.footprintTiles)
            else position
          val base: EntityBase = EntityBase(
            spec = spec,
            owner = owner,
            transform = Transform(position = spawnPosition, facing = Fixed.Zero, radius = spec.radius),
          )
          val buildingDelta: Int = if spec.isBuilding then 1 else 0
          if spec.supplyCost != 0 || spec.supplyProvided != 0 || buildingDelta != 0 then
            updatePlayer(owner, _.adjustCounts(spec.supplyCost, spec.supplyProvided, buildingDelta))
          if spec.trainableKinds.nonEmpty then
            producers = producers.updated(key, ProductionQueue.Empty)
          if spec.isDropoff then
            dropoffs = addOwned(dropoffs, owner, entityId)
            dropoffVersion += 1
          val effectiveOrders: OrderQueue =
            if spec.isBuilding || initialOrders.isEmpty then OrderQueue.Empty
            else
              initialOrders.current match
                case Some(gather: UnitOrder.Gather)
                    if spec.isWorker && resources.hasKey(gather.resourceId.value) =>
                  val harvester: HarvesterState = HarvesterState(
                    resourceId = gather.resourceId,
                    dropoffId = None,
                    stage = HarvestStage.MovingToResource,
                    dropoffVersion = 0,
                  )
                  harvesters = harvesters.updated(key, harvester)
                  entities.get(gather.resourceId.value) match
                    case Some(resBase) => OrderQueue(Vector(UnitOrder.MoveTo(resBase.transform.position)))
                    case None          => OrderQueue.Empty
                case _ =>
                  var prevPos: Vec2 = spawnPosition
                  val resolved: Vector[UnitOrder] = initialOrders.orders.flatMap: order =>
                    (order.tag: @switch) match
                      case UnitOrder.GatherTag =>
                        // Workers keep the Gather so EconomyPhase starts harvesting once it reaches the queue head,
                        // even if the patch has run out by now; other units just walk to the patch.
                        val resId: EntityId = order.asInstanceOf[UnitOrder.Gather].resourceId
                        val patchPos: Option[Vec2] = entities.get(resId.value).map(_.transform.position)
                        prevPos = patchPos.getOrElse(prevPos)
                        if spec.isWorker then Some(order) else patchPos.map(UnitOrder.MoveTo(_))
                      case UnitOrder.PatrolTag =>
                        val patrol: UnitOrder.Patrol = order.asInstanceOf[UnitOrder.Patrol]
                        val origin: Vec2 = patrol.returnPoint.getOrElse(prevPos)
                        prevPos = patrol.target
                        Some(UnitOrder.Patrol(patrol.target, Some(origin)))
                      case UnitOrder.MoveToTag =>
                        prevPos = order.asInstanceOf[UnitOrder.MoveTo].target
                        Some(order)
                      case UnitOrder.AttackMoveTag =>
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
    ): Unit =
      rules.specOf(kind) match
        case Some(spec) if spec.isBuilding =>
          // The order this building was paid with, unless it is placed without a worker's order.
          val paidQueue: Option[(EntityId, OrderQueue)] =
            for
              id <- builderId
              queue <- orders.get(id.value)
              if queue.current.contains(UnitOrder.Build(kind, anchor))
            yield (id, queue)
          if !Placement.canPlace(dynamicBlocked, resources, entities, rules.map, spec, anchor) then
            emit(GameEvent.PlacementBlocked(owner, anchor, refused = false))
            paidQueue.foreach: (id, queue) =>
              refundDroppedBuilds(id, owner, queue.pop)
              orders = orders.updated(id.value, queue.pop)
              mutated = true
          else
            val staysOnSite: Boolean =
              spec.constructionStyle == ConstructionStyle.BuilderStays && spec.buildTicks > 0
            val entityId: EntityId = nextEntityId
            val key: Int = entityId.value
            val centerPos: Vec2 = footprintCenter(anchor, spec.footprintTiles)
            val base: EntityBase = EntityBase(
              spec = spec,
              owner = owner,
              transform = Transform(position = centerPos, facing = Fixed.Zero, radius = spec.radius),
            )
            nextEntityId = entityId.next
            updatePlayer(owner, _.addBuildingCount(1))
            entities = entities.updated(key, base)
            buildings = addOwned(buildings, owner, entityId)
            vitals = vitals.updated(key, Vitals(hp = spec.maxHp, maxHp = spec.maxHp))
            velocities = velocities.updated(key, Vec2.Zero)
            orders = orders.updated(key, OrderQueue.Empty)
            dynamicBlocked = markFootprint(dynamicBlocked, rules.map, anchor, spec.footprintTiles)
            if spec.isRefinery then attachRefinery(entityId, anchor, spec.footprintTiles)
            paidQueue.foreach: (id, queue) =>
              val next: OrderQueue = if staysOnSite then queue.replaceHead(UnitOrder.Construct(entityId)) else queue.pop
              orders = orders.updated(id.value, next)
            mutated = true
            emit(GameEvent.BuildingStarted(entityId, kind, owner, anchor))
            if spec.buildTicks <= 0 then
              completeBuilding(entityId)
            else
              val construction: ConstructionState = ConstructionState(
                ticksRemaining = spec.buildTicks,
                totalTicks = spec.buildTicks,
                anchor = anchor,
                builderId = if staysOnSite then builderId else None,
              )
              underConstruction = underConstruction.updated(key, construction)
        case _ =>
          emit(GameEvent.CommandRejected(owner, s"Not a building kind: ${kind.value}"))
    end startBuilding

    /** Gives back the full price of buildings that were paid for but will not be started, because their `Build` orders
      * are missing from the worker's `next` orders. Movement never drops `Build` orders, so it does not check.
      */
    private def refundDroppedBuilds(workerId: EntityId, owner: PlayerId, next: OrderQueue): Unit =
      orders
        .get(workerId.value)
        .foreach: current =>
          current
            .buildsMissingFrom(next)
            .flatMap(build => rules.specOf(build.buildingKind))
            .foreach(spec => updatePlayer(owner, _.addResources(spec.mineralCost, spec.gasCost)))
    end refundDroppedBuilds

    private def attachRefinery(refineryId: EntityId, anchor: TileCoord, footprint: Int): Unit =
      Placement
        .geyserAt(resources, entities, anchor, footprint)
        .foreach(geyserId => setRefinery(geyserId.value, Some(refineryId)))
    end attachRefinery

    /** Frees the geyser under a refinery that is gone, so another one can be built there. */
    private def detachRefinery(refineryId: EntityId): Unit =
      resources
        .collectFirst { case (geyserKey, node) if node.refineryId.contains(refineryId) => geyserKey }
        .foreach(setRefinery(_, None))
    end detachRefinery

    private def setRefinery(geyserKey: Int, refineryId: Option[EntityId]): Unit =
      resources = resources.updated(geyserKey, resources(geyserKey).copy(refineryId = refineryId))
    end setRefinery

    private def completeBuilding(buildingId: EntityId): Unit =
      val key: Int = buildingId.value
      entities.get(key) match
        case Some(base) =>
          val spec: UnitSpec = base.spec
          if spec.supplyProvided != 0 then
            updatePlayer(base.owner, _.addSupplyCap(spec.supplyProvided))
          if spec.trainableKinds.nonEmpty then
            producers = producers.updated(key, ProductionQueue.Empty)
          if spec.isDropoff then
            dropoffs = addOwned(dropoffs, base.owner, buildingId)
            dropoffVersion += 1
          underConstruction = underConstruction - key
          mutated = true
          emit(GameEvent.BuildingCompleted(buildingId, base.kind, base.owner))
        case None =>
          if underConstruction.hasKey(key) then
            underConstruction = underConstruction - key
            mutated = true
    end completeBuilding

    private def destroyEntity(entityId: EntityId): Unit =
      val key: Int = entityId.value
      entities.get(key) match
        case None => ()

        case Some(base) =>
          val spec: UnitSpec = base.spec
          val isCompleted: Boolean = !underConstruction.hasKey(key)
          val supplyRefund: Int = -spec.supplyCost
          val supplyCapLoss: Int =
            if isCompleted then -spec.supplyProvided else 0
          val buildingDelta: Int = if spec.isBuilding then -1 else 0
          if supplyRefund != 0 || supplyCapLoss != 0 || buildingDelta != 0 then
            updatePlayer(base.owner, _.adjustCounts(supplyRefund, supplyCapLoss, buildingDelta))
          if spec.isBuilding then
            val anchor: TileCoord = buildingAnchorFromCenter(base.transform.position, spec.footprintTiles)
            dynamicBlocked = clearFootprint(dynamicBlocked, rules.map, anchor, spec.footprintTiles)
            buildings = removeOwned(buildings, base.owner, entityId)
            buildingDestroyed = true
          if spec.isRefinery then detachRefinery(entityId)
          if spec.isDropoff && isCompleted then
            dropoffs = removeOwned(dropoffs, base.owner, entityId)
            dropoffVersion += 1
          refundDroppedBuilds(entityId, base.owner, OrderQueue.Empty)
          entities = entities - key
          vitals = vitals - key
          velocities = velocities - key
          orders = orders - key
          combat = combat - key
          resources = resources - key
          harvesters = harvesters - key
          cargo = cargo - key
          producers = producers - key
          underConstruction = underConstruction - key
          mutated = true
          emit(GameEvent.EntityDestroyed(entityId, base.kind, base.owner, base.transform.position))
    end destroyEntity

    private def updatePlayer(owner: PlayerId, f: PlayerState => PlayerState): Unit =
      players.get(owner.value) match
        case Some(player) =>
          players = players.updated(owner.value, f(player))
          mutated = true
        case None => ()
    end updatePlayer

  end StateAccumulator

  /** Adds `id` to the entities of `owner` in `index`, which stay in ascending order. */
  private def addOwned(
    index: IntMap[Vector[EntityId]],
    owner: PlayerId,
    id: EntityId,
  ): IntMap[Vector[EntityId]] =
    val ownerKey: Int = owner.value
    val existing: Vector[EntityId] = index.getOrElse(ownerKey, Vector.empty)
    val updated: Vector[EntityId] =
      if existing.isEmpty || existing.last.value < id.value then existing :+ id
      else if existing.contains(id) then existing
      else
        val insertAt: Int = existing.indexWhere(_.value > id.value)
        existing.patch(insertAt, Vector(id), 0)
    index.updated(ownerKey, updated)
  end addOwned

  private def removeOwned(
    index: IntMap[Vector[EntityId]],
    owner: PlayerId,
    id: EntityId,
  ): IntMap[Vector[EntityId]] =
    val ownerKey: Int = owner.value
    index.get(ownerKey) match
      case Some(existing) =>
        val remaining: Vector[EntityId] = existing.filterNot(_ == id)
        if remaining.isEmpty then index - ownerKey
        else index.updated(ownerKey, remaining)
      case None =>
        index
  end removeOwned

  private def applyTransformBatch(
    entities: IntMap[EntityBase],
    transforms: IntPairs[Transform],
  ): IntMap[EntityBase] =
    if isBulk(transforms, entities) then
      rebuildWith(entities, transforms, _ => ()): (_, base, newTransform) =>
        base.copy(transform = newTransform)
    else
      var acc: IntMap[EntityBase] = entities
      transforms.foreach: (key, newTransform) =>
        val base: EntityBase | Null = acc.getOrNull(key)
        if base ne null then acc = acc.updated(key, base.copy(transform = newTransform))
      acc
  end applyTransformBatch

  private def applyComponentBatch[A](
    table: IntMap[A],
    entities: IntMap[EntityBase],
    updates: IntPairs[A],
  ): IntMap[A] =
    if isBulk(updates, table) then
      val newEntries: mutable.ArrayBuilder.ofInt = new mutable.ArrayBuilder.ofInt
      var acc: IntMap[A] =
        rebuildWith(table, updates, index => newEntries += index): (key, old, value) =>
          if entities.hasKey(key) then value else old
      // Not `foldLeft`, which boxes each index.
      val missing: Array[Int] = newEntries.result()
      var i: Int = 0
      while i < missing.length do
        val key: Int = updates.keys(missing(i))
        if entities.hasKey(key) then acc = acc.updated(key, updates.valueAt(missing(i)))
        i += 1
      acc
    else
      var acc: IntMap[A] = table
      updates.foreach: (key, value) =>
        if entities.hasKey(key) then acc = acc.updated(key, value)
      acc
  end applyComponentBatch

  /** Whether `rebuildWith` can take these updates, and is likely to be faster than updating entries one by one. */
  private def isBulk(updates: IntPairs[?], table: IntMap[?]): Boolean =
    updates.size >= MinBulkSize && {
      val entryCount: Int = table.size
      entryCount >= MinBulkSize && updates.size * EntriesPerBulkUpdate >= entryCount && updates.isSorted
    }
  end isBulk

  /** Rebuilds `table` in one pass, with `merge(key, old, update)` in place of each entry that has an update. The last
    * update counts where a key repeats. `onMissing` gets the index of each update without an entry, in ascending order.
    *
    * `updates` must be sorted. This relies on `IntMap` going through its keys in ascending order, as they are never
    * negative.
    */
  private inline def rebuildWith[A, U](table: IntMap[A], updates: IntPairs[U], inline onMissing: Int => Unit)(
    inline merge: (Int, A, U) => A,
  ): IntMap[A] =
    val count: Int = updates.size
    var next: Int = 0
    val rebuilt: IntMap[A] = table.transform: (key, old) =>
      while next < count && updates.keys(next) < key do
        onMissing(next)
        next += 1
      if next < count && updates.keys(next) == key then
        while next + 1 < count && updates.keys(next + 1) == key do next += 1
        val update: U = updates.valueAt(next)
        next += 1
        merge(key, old, update)
      else old
    while next < count do
      onMissing(next)
      next += 1
    rebuilt
  end rebuildWith

  /** Whether the square is on buildable ground without buildings. `Placement` adds the rules for resource nodes. */
  private[sim] def canPlaceFootprint(
    dynamicBlocked: BitSet,
    map: StaticMap,
    anchor: TileCoord,
    footprint: Int,
  ): Boolean =
    if anchor.x < 0 || anchor.y < 0 ||
      anchor.x + footprint > map.width || anchor.y + footprint > map.height
    then return false

    val endY: Int = anchor.y + footprint
    var ty: Int = anchor.y
    while ty < endY do
      var idx: Int = map.indexOf(anchor.x, ty)
      val rowEnd: Int = idx + footprint
      while idx < rowEnd do
        if !map.tiles(idx).isBuildable || dynamicBlocked.contains(idx) then return false
        idx += 1
      ty += 1
    true
  end canPlaceFootprint

  private def markFootprint(blocked: BitSet, map: StaticMap, anchor: TileCoord, footprint: Int): BitSet =
    setFootprint(blocked, map, anchor, footprint, block = true)
  end markFootprint

  private def clearFootprint(blocked: BitSet, map: StaticMap, anchor: TileCoord, footprint: Int): BitSet =
    setFootprint(blocked, map, anchor, footprint, block = false)
  end clearFootprint

  private def setFootprint(
    blocked: BitSet,
    map: StaticMap,
    anchor: TileCoord,
    footprint: Int,
    block: Boolean,
  ): BitSet =
    val minX: Int = math.max(0, anchor.x)
    val maxX: Int = math.min(map.width, anchor.x + footprint)
    val minY: Int = math.max(0, anchor.y)
    val maxY: Int = math.min(map.height, anchor.y + footprint)
    if minX >= maxX || minY >= maxY then blocked
    else
      val rowSpan: Int = maxX - minX
      var acc: BitSet = blocked
      var ty: Int = minY
      while ty < maxY do
        var idx: Int = map.indexOf(minX, ty)
        val rowEnd: Int = idx + rowSpan
        while idx < rowEnd do
          acc = if block then acc + idx else acc - idx
          idx += 1
        ty += 1
      acc
  end setFootprint

  private[sim] def footprintCenter(anchor: TileCoord, footprint: Int): Vec2 =
    val halfSpan: Fixed = Fixed.fromRatio(footprint.toLong, 2L)
    Vec2(Fixed.fromInt(anchor.x) + halfSpan, Fixed.fromInt(anchor.y) + halfSpan)
  end footprintCenter

  private[sim] def buildingAnchorFromCenter(center: Vec2, footprint: Int): TileCoord =
    val halfSpan: Fixed = Fixed.fromRatio(footprint.toLong, 2L)
    TileCoord((center.x - halfSpan).roundInt, (center.y - halfSpan).roundInt)
  end buildingAnchorFromCenter

end Reducer
