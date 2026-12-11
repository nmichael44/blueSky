package bluesky.ai

import bluesky.core.model.{ EntityBase, GameState, PlayerId }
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
        state.copy(
          entities = visibleEntities,
          vitals = state.vitals.filter((id, _) => visibleEntities.contains(id)),
          velocities = state.velocities.filter((id, _) => visibleEntities.contains(id)),
          orders = state.orders.filter((id, _) => visibleEntities.contains(id)),
        )
  end forPlayer

end FogView
