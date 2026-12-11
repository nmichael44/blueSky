package bluesky.core.sim

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.*
import bluesky.core.world.StaticMap
import scala.collection.immutable.{ BitSet, IntMap }

object Reducer:
  private inline val ZeroSupply = 0
  private inline val ZeroAmount = 0
  private inline val OneStep = 1
  private inline val ResourceUnitKindId = -1
  private inline val ResourceRadiusNum = 3L
  private inline val ResourceRadiusDen = 5L

  private val ResourceKindPlaceholder: UnitKindId = UnitKindId(ResourceUnitKindId)
  private val ResourceRadius: Fixed = Fixed.fromRatio(ResourceRadiusNum, ResourceRadiusDen)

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

      case WorldDelta.SpawnResource(kind, position, amount) =>
        val entityId: EntityId = state.nextEntityId
        val key: Int = entityId.value
        val base: EntityBase = EntityBase(
          kind = ResourceKindPlaceholder,
          owner = PlayerId.Neutral,
          transform = Transform(position = position, facing = Fixed.Zero, radius = ResourceRadius),
        )
        val nextState: GameState = state.copy(
          nextEntityId = entityId.next,
          entities = state.entities.updated(key, base),
          resources = state.resources.updated(key, ResourceNode(kind, amount)),
        )
        (nextState, Vector(GameEvent.EntitySpawned(entityId, ResourceKindPlaceholder, PlayerId.Neutral, position)))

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

      case WorldDelta.SetCombatState(entityId, combatState) =>
        if state.entities.contains(entityId.value) then
          (state.copy(combat = state.combat.updated(entityId.value, combatState)), Vector.empty)
        else (state, Vector.empty)

      case WorldDelta.SpawnProjectile(owner, startPos, targetPos, targetId, speed, damage, splashRadius) =>
        val projId: EntityId = state.nextEntityId
        val projectile: Projectile = Projectile(
          id = projId,
          owner = owner,
          position = startPos,
          targetPos = targetPos,
          targetId = targetId,
          speed = speed,
          damage = damage,
          splashRadius = splashRadius,
        )
        (
          state.copy(
            nextEntityId = projId.next,
            projectiles = state.projectiles.updated(projId.value, projectile),
          ),
          Vector.empty,
        )

      case WorldDelta.BatchUpdateProjectiles(updatedProjectiles) =>
        (state.copy(projectiles = updatedProjectiles), Vector.empty)

      case WorldDelta.SpendResources(playerId, minerals, gas) =>
        (updatePlayer(state, playerId, _.addResources(-minerals, -gas)), Vector.empty)

      case WorldDelta.AddResources(playerId, minerals, gas) =>
        (updatePlayer(state, playerId, _.addResources(minerals, gas)), Vector.empty)

      case WorldDelta.StartBuilding(kind, owner, anchor, builderId) =>
        startBuilding(state, kind, owner, anchor, builderId, rules)

      case WorldDelta.SetConstructionState(buildingId, maybeConstruction) =>
        val key: Int = buildingId.value
        maybeConstruction match
          case Some(construction) =>
            (state.copy(underConstruction = state.underConstruction.updated(key, construction)), Vector.empty)
          case None =>
            completeBuilding(state, buildingId, rules)

      case WorldDelta.SetProductionQueue(buildingId, queue) =>
        if state.entities.contains(buildingId.value) then
          (state.copy(producers = state.producers.updated(buildingId.value, queue)), Vector.empty)
        else (state, Vector.empty)

      case WorldDelta.SetHarvesterState(workerId, maybeHarvester) =>
        val key: Int = workerId.value
        maybeHarvester match
          case Some(harvester) if state.entities.contains(key) =>
            (state.copy(harvesters = state.harvesters.updated(key, harvester)), Vector.empty)
          case _ =>
            (state.copy(harvesters = state.harvesters - key), Vector.empty)

      case WorldDelta.DepleteResource(resourceId, amount) =>
        val key: Int = resourceId.value
        state.resources.get(key) match
          case Some(node) =>
            val (_, updatedNode) = node.extract(amount)
            if updatedNode.isDepleted then
              (state.copy(entities = state.entities - key, resources = state.resources - key), Vector.empty)
            else
              (state.copy(resources = state.resources.updated(key, updatedNode)), Vector.empty)
          case None =>
            (state, Vector.empty)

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

      case WorldDelta.SetFogOfWar(grids) =>
        (state.copy(fogOfWar = grids), Vector.empty)

      case WorldDelta.SetWinner(winner) =>
        if state.winner.isEmpty then (state.copy(winner = Some(winner)), Vector(GameEvent.MatchWon(winner)))
        else (state, Vector.empty)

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
        val updatedPlayers: IntMap[PlayerState] =
          updatePlayer(state, owner, p => p.addSupplyUsed(spec.supplyCost).addSupplyCap(spec.supplyProvided)).players
        val updatedProducers: IntMap[ProductionQueue] =
          if spec.trainableKinds.nonEmpty then state.producers.updated(key, ProductionQueue.Empty)
          else state.producers
        val (updatedBlocked, updatedObstacleVer) =
          if spec.isBuilding then
            val anchor: TileCoord = buildingAnchorFromCenter(position, spec.footprintTiles)
            (markFootprint(state.dynamicBlocked, rules.map, anchor, spec.footprintTiles), state.obstacleVersion + OneStep)
          else
            (state.dynamicBlocked, state.obstacleVersion)
        val nextState: GameState = state.copy(
          nextEntityId = entityId.next,
          obstacleVersion = updatedObstacleVer,
          players = updatedPlayers,
          entities = state.entities.updated(key, base),
          vitals = state.vitals.updated(key, Vitals(hp = spec.maxHp, maxHp = spec.maxHp)),
          velocities = state.velocities.updated(key, Vec2.Zero),
          orders = state.orders.updated(key, OrderQueue.Empty),
          producers = updatedProducers,
          dynamicBlocked = updatedBlocked,
        )
        val event: GameEvent = GameEvent.EntitySpawned(entityId, kind, owner, position)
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
            kind = kind,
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
            (baseNext.copy(underConstruction = baseNext.underConstruction.updated(key, construction)), Vector(startedEvent))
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
        val specOpt: Option[UnitSpec] = rules.specOf(base.kind)
        val supplyGain: Int = specOpt.map(_.supplyProvided).getOrElse(ZeroSupply)
        val updatedPlayers: IntMap[PlayerState] = updatePlayer(state, base.owner, _.addSupplyCap(supplyGain)).players
        val updatedProducers: IntMap[ProductionQueue] =
          if specOpt.exists(_.trainableKinds.nonEmpty) then state.producers.updated(key, ProductionQueue.Empty)
          else state.producers
        val nextState: GameState = state.copy(
          players = updatedPlayers,
          producers = updatedProducers,
          underConstruction = state.underConstruction - key,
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
        val specOpt: Option[UnitSpec] = rules.specOf(base.kind)
        val supplyRefund: Int = specOpt.map(spec => -spec.supplyCost).getOrElse(ZeroSupply)
        val supplyCapLoss: Int =
          if !state.underConstruction.contains(key) then specOpt.map(spec => -spec.supplyProvided).getOrElse(ZeroSupply)
          else ZeroSupply
        val updatedPlayers: IntMap[PlayerState] =
          updatePlayer(state, base.owner, p => p.addSupplyUsed(supplyRefund).addSupplyCap(supplyCapLoss)).players
        val (updatedBlocked, updatedObstacleVer) =
          specOpt.filter(_.isBuilding) match
            case Some(spec) =>
              val anchor: TileCoord = buildingAnchorFromCenter(base.transform.position, spec.footprintTiles)
              (clearFootprint(state.dynamicBlocked, rules.map, anchor, spec.footprintTiles), state.obstacleVersion + OneStep)
            case None =>
              (state.dynamicBlocked, state.obstacleVersion)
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
          dynamicBlocked = updatedBlocked,
        )
        val event: GameEvent = GameEvent.EntityDestroyed(entityId, base.owner, base.transform.position)
        (nextState, Vector(event))
  end destroyEntity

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

  private def buildingAnchorFromCenter(center: Vec2, footprint: Int): TileCoord =
    val halfSpan: Fixed = Fixed.fromRatio(footprint.toLong, 2L)
    TileCoord((center.x - halfSpan).roundInt, (center.y - halfSpan).roundInt)
  end buildingAnchorFromCenter

end Reducer
