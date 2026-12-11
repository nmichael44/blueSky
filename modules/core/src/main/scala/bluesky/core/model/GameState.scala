package bluesky.core.model

import bluesky.core.math.{ DeterministicRng, Vec2 }
import bluesky.core.world.SpatialGrid
import scala.collection.immutable.{ BitSet, IntMap }

/** Immutable simulation world state using Hybrid ECS backed by deterministic `IntMap`s. */
final case class GameState(
  tick: Tick,
  rng: DeterministicRng,
  nextEntityId: EntityId,
  obstacleVersion: Int,
  players: IntMap[PlayerState],
  entities: IntMap[EntityBase],
  vitals: IntMap[Vitals],
  velocities: IntMap[Vec2],
  orders: IntMap[OrderQueue],
  dynamicBlocked: BitSet,
  spatialGrid: SpatialGrid,
) derives CanEqual:
  def entityCount: Int = entities.size
  def playerOf(id: PlayerId): Option[PlayerState] = players.get(id.value)
  def entityOf(id: EntityId): Option[EntityBase] = entities.get(id.value)
end GameState

object GameState:
  private inline val InitialObstacleVersion = 0

  def initial(seed: Long, players: Vector[PlayerState]): GameState =
    val playerTable: IntMap[PlayerState] =
      players.foldLeft(IntMap.empty[PlayerState]): (acc, player) =>
        acc.updated(player.id.value, player)
    GameState(
      tick = Tick.Zero,
      rng = DeterministicRng.fromSeed(seed),
      nextEntityId = EntityId.First,
      obstacleVersion = InitialObstacleVersion,
      players = playerTable,
      entities = IntMap.empty,
      vitals = IntMap.empty,
      velocities = IntMap.empty,
      orders = IntMap.empty,
      dynamicBlocked = BitSet.empty,
      spatialGrid = SpatialGrid.Empty,
    )
  end initial
end GameState
