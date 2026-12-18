package bluesky.core.sim

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.*
import bluesky.core.world.{ FlowFieldCache, SpatialGrid, VisionGrid }
import scala.collection.immutable.IntMap

enum CommandPayload(val tag: Int):
  case SpawnUnit(kind: UnitKindId, position: Vec2) extends CommandPayload(CommandPayload.TagSpawnUnit)
  case SpawnResourceNode(kind: ResourceKind, position: Vec2, amount: Int)
      extends CommandPayload(CommandPayload.TagSpawnResourceNode)
  case IssueOrder(entityIds: Vector[EntityId], order: UnitOrder, queued: Boolean)
      extends CommandPayload(CommandPayload.TagIssueOrder)
  case StopUnits(entityIds: Vector[EntityId]) extends CommandPayload(CommandPayload.TagStopUnits)
  case TrainUnit(buildingId: EntityId, unitKind: UnitKindId) extends CommandPayload(CommandPayload.TagTrainUnit)
  case PlaceBuilding(workerId: EntityId, buildingKind: UnitKindId, anchor: TileCoord)
      extends CommandPayload(CommandPayload.TagPlaceBuilding)
  case DebugDealDamage(target: EntityId, amount: Fixed) extends CommandPayload(CommandPayload.TagDebugDealDamage)
end CommandPayload

object CommandPayload:
  inline val TagSpawnUnit = 0
  inline val TagSpawnResourceNode = 1
  inline val TagIssueOrder = 2
  inline val TagStopUnits = 3
  inline val TagTrainUnit = 4
  inline val TagPlaceBuilding = 5
  inline val TagDebugDealDamage = 6
end CommandPayload

final case class PlayerCommand(
  tick: Tick,
  playerId: PlayerId,
  payload: CommandPayload,
)

/** Internal simulation state mutations produced by phases and applied only by `Reducer`. */
enum WorldDelta(val tag: Int):
  case SpawnEntity(
    kind: UnitKindId,
    owner: PlayerId,
    position: Vec2,
    initialOrders: OrderQueue = OrderQueue.Empty,
  ) extends WorldDelta(WorldDelta.TagSpawnEntity)
  case SpawnResource(kind: ResourceKind, position: Vec2, amount: Int)
      extends WorldDelta(WorldDelta.TagSpawnResource)
  case SetOrderQueue(entityId: EntityId, queue: OrderQueue)
      extends WorldDelta(WorldDelta.TagSetOrderQueue)
  case BatchUpdateMovement(
    transforms: Vector[(Int, Transform)],
    velocities: Vector[(Int, Vec2)],
    orders: Vector[(Int, OrderQueue)],
  ) extends WorldDelta(WorldDelta.TagBatchUpdateMovement)
  case SetCombatState(entityId: EntityId, state: CombatState)
      extends WorldDelta(WorldDelta.TagSetCombatState)
  case SpawnProjectile(
    owner: PlayerId,
    startPos: Vec2,
    targetPos: Vec2,
    targetId: Option[EntityId],
    speed: Fixed,
    damage: Fixed,
    splashRadius: Fixed,
  ) extends WorldDelta(WorldDelta.TagSpawnProjectile)
  case BatchUpdateProjectiles(projectiles: IntMap[Projectile])
      extends WorldDelta(WorldDelta.TagBatchUpdateProjectiles)
  case SpendResources(playerId: PlayerId, minerals: Int, gas: Int)
      extends WorldDelta(WorldDelta.TagSpendResources)
  case AddResources(playerId: PlayerId, minerals: Int, gas: Int)
      extends WorldDelta(WorldDelta.TagAddResources)
  case StartBuilding(kind: UnitKindId, owner: PlayerId, anchor: TileCoord, builderId: Option[EntityId])
      extends WorldDelta(WorldDelta.TagStartBuilding)
  case SetConstructionState(buildingId: EntityId, state: Option[ConstructionState])
      extends WorldDelta(WorldDelta.TagSetConstructionState)
  case SetProductionQueue(buildingId: EntityId, queue: ProductionQueue)
      extends WorldDelta(WorldDelta.TagSetProductionQueue)
  case EnqueueProduction(buildingId: EntityId, item: ProductionItem)
      extends WorldDelta(WorldDelta.TagEnqueueProduction)
  case SetRallyPoint(
    buildingId: EntityId,
    rallyPoint: Option[Vec2],
    orders: Vector[UnitOrder],
    queued: Boolean,
  ) extends WorldDelta(WorldDelta.TagSetRallyPoint)
  case SetHarvesterState(workerId: EntityId, state: Option[HarvesterState])
      extends WorldDelta(WorldDelta.TagSetHarvesterState)
  case DepleteResource(resourceId: EntityId, amount: Int)
      extends WorldDelta(WorldDelta.TagDepleteResource)
  case DealDamage(target: EntityId, amount: Fixed)
      extends WorldDelta(WorldDelta.TagDealDamage)
  case DestroyEntity(entityId: EntityId)
      extends WorldDelta(WorldDelta.TagDestroyEntity)
  case SetSpatialGrid(grid: SpatialGrid)
      extends WorldDelta(WorldDelta.TagSetSpatialGrid)
  case SetFogOfWar(grids: IntMap[VisionGrid])
      extends WorldDelta(WorldDelta.TagSetFogOfWar)
  case SetFlowFieldCache(cache: FlowFieldCache)
      extends WorldDelta(WorldDelta.TagSetFlowFieldCache)
  case SetWinner(winner: PlayerId)
      extends WorldDelta(WorldDelta.TagSetWinner)
  case AdvanceTick
      extends WorldDelta(WorldDelta.TagAdvanceTick)
end WorldDelta

object WorldDelta:
  inline val TagSpawnEntity = 0
  inline val TagSpawnResource = 1
  inline val TagSetOrderQueue = 2
  inline val TagBatchUpdateMovement = 3
  inline val TagSetCombatState = 4
  inline val TagSpawnProjectile = 5
  inline val TagBatchUpdateProjectiles = 6
  inline val TagSpendResources = 7
  inline val TagAddResources = 8
  inline val TagStartBuilding = 9
  inline val TagSetConstructionState = 10
  inline val TagSetProductionQueue = 11
  inline val TagEnqueueProduction = 12
  inline val TagSetRallyPoint = 13
  inline val TagSetHarvesterState = 14
  inline val TagDepleteResource = 15
  inline val TagDealDamage = 16
  inline val TagDestroyEntity = 17
  inline val TagSetSpatialGrid = 18
  inline val TagSetFogOfWar = 19
  inline val TagSetWinner = 20
  inline val TagAdvanceTick = 21
  inline val TagSetFlowFieldCache = 22
end WorldDelta

/** External domain notifications emitted during a tick for UI, audio, VFX, and telemetry. */
enum GameEvent(val tag: Int):
  case EntitySpawned(entityId: EntityId, kind: UnitKindId, owner: PlayerId, position: Vec2)
      extends GameEvent(GameEvent.TagEntitySpawned)
  case OrderIssued(entityId: EntityId, order: UnitOrder, queued: Boolean)
      extends GameEvent(GameEvent.TagOrderIssued)
  case EntityDestroyed(entityId: EntityId, owner: PlayerId, position: Vec2)
      extends GameEvent(GameEvent.TagEntityDestroyed)
  case WeaponFired(attackerId: EntityId, targetId: EntityId, from: Vec2, to: Vec2)
      extends GameEvent(GameEvent.TagWeaponFired)
  case ProjectileImpacted(position: Vec2, splashRadius: Fixed)
      extends GameEvent(GameEvent.TagProjectileImpacted)
  case BuildingStarted(entityId: EntityId, kind: UnitKindId, owner: PlayerId, anchor: TileCoord)
      extends GameEvent(GameEvent.TagBuildingStarted)
  case BuildingCompleted(entityId: EntityId, kind: UnitKindId, owner: PlayerId)
      extends GameEvent(GameEvent.TagBuildingCompleted)
  case ResourcesDeposited(playerId: PlayerId, kind: ResourceKind, amount: Int)
      extends GameEvent(GameEvent.TagResourcesDeposited)
  case InsufficientResources(playerId: PlayerId, kind: ResourceKind)
      extends GameEvent(GameEvent.TagInsufficientResources)
  case SupplyBlocked(playerId: PlayerId)
      extends GameEvent(GameEvent.TagSupplyBlocked)
  case TechPrerequisiteMissing(playerId: PlayerId, requiredKind: UnitKindId)
      extends GameEvent(GameEvent.TagTechPrerequisiteMissing)
  case PlacementBlocked(playerId: PlayerId, anchor: TileCoord)
      extends GameEvent(GameEvent.TagPlacementBlocked)
  case MatchWon(winner: PlayerId)
      extends GameEvent(GameEvent.TagMatchWon)
  case CommandRejected(playerId: PlayerId, reason: String)
      extends GameEvent(GameEvent.TagCommandRejected)
end GameEvent

object GameEvent:
  inline val TagEntitySpawned = 0
  inline val TagOrderIssued = 1
  inline val TagEntityDestroyed = 2
  inline val TagWeaponFired = 3
  inline val TagProjectileImpacted = 4
  inline val TagBuildingStarted = 5
  inline val TagBuildingCompleted = 6
  inline val TagResourcesDeposited = 7
  inline val TagInsufficientResources = 8
  inline val TagSupplyBlocked = 9
  inline val TagTechPrerequisiteMissing = 10
  inline val TagPlacementBlocked = 11
  inline val TagMatchWon = 12
  inline val TagCommandRejected = 13
end GameEvent
