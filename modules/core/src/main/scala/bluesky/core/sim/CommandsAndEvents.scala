package bluesky.core.sim

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.{ EntityId, OrderQueue, PlayerId, Tick, Transform, UnitKindId, UnitOrder }
import bluesky.core.world.SpatialGrid
import scala.collection.immutable.IntMap

enum CommandPayload derives CanEqual:
  case SpawnUnit(kind: UnitKindId, position: Vec2)
  case IssueOrder(entityIds: Vector[EntityId], order: UnitOrder, queued: Boolean)
  case StopUnits(entityIds: Vector[EntityId])
  case DebugDealDamage(target: EntityId, amount: Fixed)
end CommandPayload

final case class PlayerCommand(
  tick: Tick,
  playerId: PlayerId,
  payload: CommandPayload,
) derives CanEqual

/** Internal simulation state mutations produced by phases and applied only by `Reducer`. */
enum WorldDelta derives CanEqual:
  case SpawnEntity(kind: UnitKindId, owner: PlayerId, position: Vec2)
  case SetOrderQueue(entityId: EntityId, queue: OrderQueue)
  case BatchUpdateMovement(
    transforms: IntMap[Transform],
    velocities: IntMap[Vec2],
    orders: IntMap[OrderQueue],
  )
  case DealDamage(target: EntityId, amount: Fixed)
  case DestroyEntity(entityId: EntityId)
  case SetSpatialGrid(grid: SpatialGrid)
  case AdvanceTick
end WorldDelta

/** External domain notifications emitted during a tick for UI, audio, VFX, and telemetry. */
enum GameEvent derives CanEqual:
  case EntitySpawned(entityId: EntityId, kind: UnitKindId, owner: PlayerId, position: Vec2)
  case OrderIssued(entityId: EntityId, order: UnitOrder, queued: Boolean)
  case EntityDestroyed(entityId: EntityId, owner: PlayerId, position: Vec2)
  case CommandRejected(playerId: PlayerId, reason: String)
end GameEvent
