package bluesky.ai

import bluesky.core.model.{ EntityBase, EntityId, GameState, PlayerId, PlayerState, ResourceNode }
import bluesky.core.world.VisionGrid
import scala.collection.immutable.IntMap

/** Filters `GameState` through a player's `VisionGrid` so AI fibers can never maphack. */
object FogView:

  def forPlayer(state: GameState, playerId: PlayerId): GameState =
    state.fogOfWar.get(playerId.value) match
      case None =>
        state
      case Some(vision) =>
        val visibleEntities: IntMap[EntityBase] =
          state.entities.filter: (_, base) =>
            base.owner == playerId ||
              base.owner.isNeutral ||
              vision.isVisible(base.transform.position.x.floorInt, base.transform.position.y.floorInt)
        val visibleDropoffs: IntMap[Vector[EntityId]] =
          state.dropoffs.flatMap: (ownerId, playerDropoffs) =>
            if ownerId == playerId.value then Some(ownerId -> playerDropoffs)
            else
              val visible: Vector[EntityId] = playerDropoffs.filter(id => visibleEntities.contains(id.value))
              if visible.isEmpty then None else Some(ownerId -> visible)
        // A geyser must not give away a refinery that the player cannot see.
        val visibleResources: IntMap[ResourceNode] =
          state.resources.map: (id, node) =>
            id -> node.copy(refineryId = node.refineryId.filter(refinery => visibleEntities.contains(refinery.value)))
        val visiblePlayers: IntMap[PlayerState] =
          state.players.map: (ownerId, player) =>
            if ownerId == playerId.value then ownerId -> player
            else ownerId -> player.copy(buildingCount = 0)
        state.copy(
          players = visiblePlayers,
          entities = visibleEntities,
          vitals = state.vitals.filter((id, _) => visibleEntities.contains(id)),
          velocities = state.velocities.filter((id, _) => visibleEntities.contains(id)),
          orders = state.orders.filter((id, _) => visibleEntities.contains(id)),
          resources = visibleResources,
          dropoffs = visibleDropoffs,
        )
  end forPlayer

end FogView
