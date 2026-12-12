package bluesky.core.sim

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.*
import bluesky.core.world.{ SpatialGrid, VisionGrid }
import scala.collection.immutable.IntMap

enum CommandPayload(val tag: Int) derives CanEqual:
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
  inline val TagSpawnUnit = 1
  inline val TagSpawnResourceNode = 2
  inline val TagIssueOrder = 3
  inline val TagStopUnits = 4
  inline val TagTrainUnit = 5
  inline val TagPlaceBuilding = 6
  inline val TagDebugDealDamage = 7
end CommandPayload

final case class PlayerCommand(
  tick: Tick,
  playerId: PlayerId,
  payload: CommandPayload,
) derives CanEqual

/** Internal simulation state mutations produced by phases and applied only by `Reducer`. */
enum WorldDelta(val tag: Int) derives CanEqual:
  case SpawnEntity(kind: UnitKindId, owner: PlayerId, position: Vec2)
      extends WorldDelta(WorldDelta.TagSpawnEntity)
  case SpawnResource(kind: ResourceKind, position: Vec2, amount: Int)
      extends WorldDelta(WorldDelta.TagSpawnResource)
  case SetOrderQueue(entityId: EntityId, queue: OrderQueue)
      extends WorldDelta(WorldDelta.TagSetOrderQueue)
  case BatchUpdateMovement(
    transforms: IntMap[Transform],
    velocities: IntMap[Vec2],
    orders: IntMap[OrderQueue],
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
  case SetWinner(winner: PlayerId)
      extends WorldDelta(WorldDelta.TagSetWinner)
  case AdvanceTick
      extends WorldDelta(WorldDelta.TagAdvanceTick)
end WorldDelta

object WorldDelta:
  inline val TagSpawnEntity = 1
  inline val TagSpawnResource = 2
  inline val TagSetOrderQueue = 3
  inline val TagBatchUpdateMovement = 4
  inline val TagSetCombatState = 5
  inline val TagSpawnProjectile = 6
  inline val TagBatchUpdateProjectiles = 7
  inline val TagSpendResources = 8
  inline val TagAddResources = 9
  inline val TagStartBuilding = 10
  inline val TagSetConstructionState = 11
  inline val TagSetProductionQueue = 12
  inline val TagSetHarvesterState = 13
  inline val TagDepleteResource = 14
  inline val TagDealDamage = 15
  inline val TagDestroyEntity = 16
  inline val TagSetSpatialGrid = 17
  inline val TagSetFogOfWar = 18
  inline val TagSetWinner = 19
  inline val TagAdvanceTick = 20
end WorldDelta

/** External domain notifications emitted during a tick for UI, audio, VFX, and telemetry. */
enum GameEvent(val tag: Int) derives CanEqual:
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
  inline val TagEntitySpawned = 1
  inline val TagOrderIssued = 2
  inline val TagEntityDestroyed = 3
  inline val TagWeaponFired = 4
  inline val TagProjectileImpacted = 5
  inline val TagBuildingStarted = 6
  inline val TagBuildingCompleted = 7
  inline val TagResourcesDeposited = 8
  inline val TagInsufficientResources = 9
  inline val TagSupplyBlocked = 10
  inline val TagTechPrerequisiteMissing = 11
  inline val TagPlacementBlocked = 12
  inline val TagMatchWon = 13
  inline val TagCommandRejected = 14
end GameEvent
