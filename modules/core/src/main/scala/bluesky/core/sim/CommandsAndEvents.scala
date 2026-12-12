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
enum WorldDelta derives CanEqual:
  case SpawnEntity(kind: UnitKindId, owner: PlayerId, position: Vec2)
  case SpawnResource(kind: ResourceKind, position: Vec2, amount: Int)
  case SetOrderQueue(entityId: EntityId, queue: OrderQueue)
  case BatchUpdateMovement(
    transforms: IntMap[Transform],
    velocities: IntMap[Vec2],
    orders: IntMap[OrderQueue],
  )
  case SetCombatState(entityId: EntityId, state: CombatState)
  case SpawnProjectile(
    owner: PlayerId,
    startPos: Vec2,
    targetPos: Vec2,
    targetId: Option[EntityId],
    speed: Fixed,
    damage: Fixed,
    splashRadius: Fixed,
  )
  case BatchUpdateProjectiles(projectiles: IntMap[Projectile])
  case SpendResources(playerId: PlayerId, minerals: Int, gas: Int)
  case AddResources(playerId: PlayerId, minerals: Int, gas: Int)
  case StartBuilding(kind: UnitKindId, owner: PlayerId, anchor: TileCoord, builderId: Option[EntityId])
  case SetConstructionState(buildingId: EntityId, state: Option[ConstructionState])
  case SetProductionQueue(buildingId: EntityId, queue: ProductionQueue)
  case SetHarvesterState(workerId: EntityId, state: Option[HarvesterState])
  case DepleteResource(resourceId: EntityId, amount: Int)
  case DealDamage(target: EntityId, amount: Fixed)
  case DestroyEntity(entityId: EntityId)
  case SetSpatialGrid(grid: SpatialGrid)
  case SetFogOfWar(grids: IntMap[VisionGrid])
  case SetWinner(winner: PlayerId)
  case AdvanceTick
end WorldDelta

/** External domain notifications emitted during a tick for UI, audio, VFX, and telemetry. */
enum GameEvent derives CanEqual:
  case EntitySpawned(entityId: EntityId, kind: UnitKindId, owner: PlayerId, position: Vec2)
  case OrderIssued(entityId: EntityId, order: UnitOrder, queued: Boolean)
  case EntityDestroyed(entityId: EntityId, owner: PlayerId, position: Vec2)
  case WeaponFired(attackerId: EntityId, targetId: EntityId, from: Vec2, to: Vec2)
  case ProjectileImpacted(position: Vec2, splashRadius: Fixed)
  case BuildingStarted(entityId: EntityId, kind: UnitKindId, owner: PlayerId, anchor: TileCoord)
  case BuildingCompleted(entityId: EntityId, kind: UnitKindId, owner: PlayerId)
  case ResourcesDeposited(playerId: PlayerId, kind: ResourceKind, amount: Int)
  case InsufficientResources(playerId: PlayerId, kind: ResourceKind)
  case SupplyBlocked(playerId: PlayerId)
  case TechPrerequisiteMissing(playerId: PlayerId, requiredKind: UnitKindId)
  case PlacementBlocked(playerId: PlayerId, anchor: TileCoord)
  case MatchWon(winner: PlayerId)
  case CommandRejected(playerId: PlayerId, reason: String)
end GameEvent
