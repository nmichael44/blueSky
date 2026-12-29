package bluesky.core.sim

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.*
import bluesky.core.util.IntPairs
import bluesky.core.world.{ FlowFieldCache, SpatialGrid, VisionGrid }
import scala.collection.immutable.IntMap

enum CommandPayload(val tag: Int):
  case SpawnUnit(kind: UnitKindId, position: Vec2) extends CommandPayload(CommandPayload.SpawnUnitTag)
  case SpawnResourceNode(kind: ResourceKind, position: Vec2, amount: Int)
      extends CommandPayload(CommandPayload.SpawnResourceNodeTag)
  case IssueOrder(entityIds: Vector[EntityId], order: UnitOrder, queued: Boolean)
      extends CommandPayload(CommandPayload.IssueOrderTag)
  case StopUnits(entityIds: Vector[EntityId]) extends CommandPayload(CommandPayload.StopUnitsTag)
  case TrainUnit(buildingId: EntityId, unitKind: UnitKindId) extends CommandPayload(CommandPayload.TrainUnitTag)

  /** Pays for a building and sends the worker to build it, after its other orders when `queued`. */
  case PlaceBuilding(workerId: EntityId, buildingKind: UnitKindId, anchor: TileCoord, queued: Boolean)
      extends CommandPayload(CommandPayload.PlaceBuildingTag)
  case DebugDealDamage(target: EntityId, amount: Fixed) extends CommandPayload(CommandPayload.DebugDealDamageTag)

  /** Removes the item at `queueIndex` (0 = currently training) from a building's production queue with a refund. */
  case CancelProduction(buildingId: EntityId, queueIndex: Int)
      extends CommandPayload(CommandPayload.CancelProductionTag)

  /** Cancels a building that is still under construction, removing it for a partial refund. */
  case CancelConstruction(buildingId: EntityId) extends CommandPayload(CommandPayload.CancelConstructionTag)

  /** Sends workers that carry cargo to deliver it now, then on to the node they were working on or heading for.
    * Workers without cargo ignore it.
    */
  case ReturnCargo(entityIds: Vector[EntityId]) extends CommandPayload(CommandPayload.ReturnCargoTag)

  /** Takes workers off the buildings they are working on, which are paused until another worker resumes them. Other
    * units ignore it.
    */
  case HaltConstruction(entityIds: Vector[EntityId]) extends CommandPayload(CommandPayload.HaltConstructionTag)
end CommandPayload

object CommandPayload:
  inline val SpawnUnitTag = 0
  inline val SpawnResourceNodeTag = 1
  inline val IssueOrderTag = 2
  inline val StopUnitsTag = 3
  inline val TrainUnitTag = 4
  inline val PlaceBuildingTag = 5
  inline val DebugDealDamageTag = 6
  inline val CancelProductionTag = 7
  inline val CancelConstructionTag = 8
  inline val ReturnCargoTag = 9
  inline val HaltConstructionTag = 10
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
  ) extends WorldDelta(WorldDelta.SpawnEntityTag)
  case SpawnResource(kind: ResourceKind, position: Vec2, amount: Int)
      extends WorldDelta(WorldDelta.SpawnResourceTag)
  case SetOrderQueue(entityId: EntityId, queue: OrderQueue)
      extends WorldDelta(WorldDelta.SetOrderQueueTag)
  case BatchUpdateMovement(
    transforms: IntPairs[Transform],
    velocities: IntPairs[Vec2],
    orders: IntPairs[OrderQueue],
  ) extends WorldDelta(WorldDelta.BatchUpdateMovementTag)
  case SetCombatState(entityId: EntityId, state: CombatState)
      extends WorldDelta(WorldDelta.SetCombatStateTag)
  case SpawnProjectile(
    owner: PlayerId,
    startPos: Vec2,
    targetPos: Vec2,
    targetId: Option[EntityId],
    speed: Fixed,
    damage: Fixed,
    splashRadius: Fixed,
  ) extends WorldDelta(WorldDelta.SpawnProjectileTag)
  case BatchUpdateProjectiles(projectiles: IntMap[Projectile])
      extends WorldDelta(WorldDelta.BatchUpdateProjectilesTag)
  case SpendResources(playerId: PlayerId, minerals: Int, gas: Int)
      extends WorldDelta(WorldDelta.SpendResourcesTag)
  case AddResources(playerId: PlayerId, minerals: Int, gas: Int)
      extends WorldDelta(WorldDelta.AddResourcesTag)
  case StartBuilding(kind: UnitKindId, owner: PlayerId, anchor: TileCoord, builderId: Option[EntityId])
      extends WorldDelta(WorldDelta.StartBuildingTag)
  case SetConstructionState(buildingId: EntityId, state: Option[ConstructionState])
      extends WorldDelta(WorldDelta.SetConstructionStateTag)
  case SetProductionQueue(buildingId: EntityId, queue: ProductionQueue)
      extends WorldDelta(WorldDelta.SetProductionQueueTag)
  case EnqueueProduction(buildingId: EntityId, item: ProductionItem)
      extends WorldDelta(WorldDelta.EnqueueProductionTag)
  case RemoveProductionItem(buildingId: EntityId, queueIndex: Int)
      extends WorldDelta(WorldDelta.RemoveProductionItemTag)
  case SetRallyPoint(
    buildingId: EntityId,
    rallyPoint: Option[Vec2],
    orders: Vector[UnitOrder],
    queued: Boolean,
  ) extends WorldDelta(WorldDelta.SetRallyPointTag)
  case SetHarvesterState(workerId: EntityId, state: Option[HarvesterState])
      extends WorldDelta(WorldDelta.SetHarvesterStateTag)
  case SetCargo(workerId: EntityId, cargo: Option[Cargo])
      extends WorldDelta(WorldDelta.SetCargoTag)
  case DepleteResource(resourceId: EntityId, amount: Int, playerId: PlayerId)
      extends WorldDelta(WorldDelta.DepleteResourceTag)
  case DealDamage(target: EntityId, amount: Fixed, attacker: PlayerId)
      extends WorldDelta(WorldDelta.DealDamageTag)
  case DestroyEntity(entityId: EntityId)
      extends WorldDelta(WorldDelta.DestroyEntityTag)
  case SetSpatialGrid(grid: SpatialGrid)
      extends WorldDelta(WorldDelta.SetSpatialGridTag)
  case SetFogOfWar(grids: IntMap[VisionGrid], rememberedBuildings: IntMap[IntMap[RememberedBuilding]])
      extends WorldDelta(WorldDelta.SetFogOfWarTag)
  case SetFlowFieldCaches(caches: IntMap[FlowFieldCache])
      extends WorldDelta(WorldDelta.SetFlowFieldCachesTag)
  case SetMatchOutcome(outcome: MatchOutcome)
      extends WorldDelta(WorldDelta.SetMatchOutcomeTag)
  case AdvanceTick
      extends WorldDelta(WorldDelta.AdvanceTickTag)
end WorldDelta

object WorldDelta:
  inline val SpawnEntityTag = 0
  inline val SpawnResourceTag = 1
  inline val SetOrderQueueTag = 2
  inline val BatchUpdateMovementTag = 3
  inline val SetCombatStateTag = 4
  inline val SpawnProjectileTag = 5
  inline val BatchUpdateProjectilesTag = 6
  inline val SpendResourcesTag = 7
  inline val AddResourcesTag = 8
  inline val StartBuildingTag = 9
  inline val SetConstructionStateTag = 10
  inline val SetProductionQueueTag = 11
  inline val EnqueueProductionTag = 12
  inline val SetRallyPointTag = 13
  inline val SetHarvesterStateTag = 14
  inline val DepleteResourceTag = 15
  inline val DealDamageTag = 16
  inline val DestroyEntityTag = 17
  inline val SetSpatialGridTag = 18
  inline val SetFogOfWarTag = 19
  inline val SetMatchOutcomeTag = 20
  inline val AdvanceTickTag = 21
  inline val SetFlowFieldCachesTag = 22
  inline val RemoveProductionItemTag = 23
  inline val SetCargoTag = 24
end WorldDelta

/** External domain notifications emitted during a tick for UI, audio, VFX, and telemetry. */
enum GameEvent(val tag: Int):
  case EntitySpawned(entityId: EntityId, kind: UnitKindId, owner: PlayerId, position: Vec2)
      extends GameEvent(GameEvent.EntitySpawnedTag)
  case OrderIssued(entityId: EntityId, order: UnitOrder, queued: Boolean)
      extends GameEvent(GameEvent.OrderIssuedTag)

  /** Also emitted for a cancelled building, after its `ConstructionCancelled`. */
  case EntityDestroyed(entityId: EntityId, kind: UnitKindId, owner: PlayerId, position: Vec2)
      extends GameEvent(GameEvent.EntityDestroyedTag)
  case WeaponFired(attackerId: EntityId, targetId: EntityId, from: Vec2, to: Vec2)
      extends GameEvent(GameEvent.WeaponFiredTag)
  case ProjectileImpacted(position: Vec2, splashRadius: Fixed)
      extends GameEvent(GameEvent.ProjectileImpactedTag)
  case BuildingStarted(entityId: EntityId, kind: UnitKindId, owner: PlayerId, anchor: TileCoord)
      extends GameEvent(GameEvent.BuildingStartedTag)
  case BuildingCompleted(entityId: EntityId, kind: UnitKindId, owner: PlayerId)
      extends GameEvent(GameEvent.BuildingCompletedTag)
  case ResourcesDeposited(playerId: PlayerId, kind: ResourceKind, amount: Int)
      extends GameEvent(GameEvent.ResourcesDepositedTag)
  case InsufficientResources(playerId: PlayerId, kind: ResourceKind)
      extends GameEvent(GameEvent.InsufficientResourcesTag)
  case SupplyBlocked(playerId: PlayerId)
      extends GameEvent(GameEvent.SupplyBlockedTag)
  case TechPrerequisiteMissing(playerId: PlayerId, requiredKind: UnitKindId)
      extends GameEvent(GameEvent.TechPrerequisiteMissingTag)

  /** Something is in the way of a building. `refused` when the order was refused at once, otherwise the worker only
    * found out later and gives up.
    */
  case PlacementBlocked(playerId: PlayerId, anchor: TileCoord, refused: Boolean)
      extends GameEvent(GameEvent.PlacementBlockedTag)
  case MatchEnded(outcome: MatchOutcome)
      extends GameEvent(GameEvent.MatchEndedTag)
  case CommandRejected(playerId: PlayerId, reason: String)
      extends GameEvent(GameEvent.CommandRejectedTag)
  case ProductionCancelled(
    buildingId: EntityId,
    unitKind: UnitKindId,
    owner: PlayerId,
    refundedMinerals: Int,
    refundedGas: Int,
  ) extends GameEvent(GameEvent.ProductionCancelledTag)
  case ConstructionCancelled(
    buildingId: EntityId,
    kind: UnitKindId,
    owner: PlayerId,
    refundedMinerals: Int,
    refundedGas: Int,
  ) extends GameEvent(GameEvent.ConstructionCancelledTag)

  /** No way leads to the building site at `anchor`, as far as the player knows. `refused` as in `PlacementBlocked`. */
  case SiteUnreachable(playerId: PlayerId, anchor: TileCoord, refused: Boolean)
      extends GameEvent(GameEvent.SiteUnreachableTag)

  /** An entity was hit. `attacker` can be its own `owner`, because splash damage hits everyone. */
  case EntityDamaged(entityId: EntityId, kind: UnitKindId, owner: PlayerId, attacker: PlayerId, position: Vec2)
      extends GameEvent(GameEvent.EntityDamagedTag)

  /** A worker of `playerId` took the last of a mineral patch or geyser. */
  case ResourceDepleted(resourceId: EntityId, kind: ResourceKind, playerId: PlayerId, position: Vec2)
      extends GameEvent(GameEvent.ResourceDepletedTag)
end GameEvent

object GameEvent:
  inline val EntitySpawnedTag = 0
  inline val OrderIssuedTag = 1
  inline val EntityDestroyedTag = 2
  inline val WeaponFiredTag = 3
  inline val ProjectileImpactedTag = 4
  inline val BuildingStartedTag = 5
  inline val BuildingCompletedTag = 6
  inline val ResourcesDepositedTag = 7
  inline val InsufficientResourcesTag = 8
  inline val SupplyBlockedTag = 9
  inline val TechPrerequisiteMissingTag = 10
  inline val PlacementBlockedTag = 11
  inline val MatchEndedTag = 12
  inline val CommandRejectedTag = 13
  inline val ProductionCancelledTag = 14
  inline val ConstructionCancelledTag = 15
  inline val SiteUnreachableTag = 16
  inline val EntityDamagedTag = 17
  inline val ResourceDepletedTag = 18
end GameEvent
