package bluesky.ai

import bluesky.core.model.*
import bluesky.core.sim.PlayerKnowledge
import scala.collection.immutable.IntMap

/** Filters `GameState` through a player's `VisionGrid` so AI fibers can never maphack. Enemy buildings in the fog
  * of war are shown the way the player last saw them.
  */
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
        val inFog: IntMap[RememberedBuilding] = PlayerKnowledge.buildingsInFog(state, playerId)
        val knownEntities: IntMap[EntityBase] =
          visibleEntities ++ inFog.map((id, remembered) => id -> remembered.base)
        val knownBuildings: Map[Int, Vector[EntityId]] =
          knownEntities.toVector
            .collect:
              case (id, base) if base.spec.isBuilding => base.owner.value -> EntityId(id)
            .groupMap(_._1)(_._2)
        val knownConstruction: IntMap[ConstructionState] =
          state.underConstruction.filter((id, _) => visibleEntities.contains(id)) ++
            inFog.flatMap((id, remembered) => remembered.construction.map(id -> _))
        // Taken from what is known, because the real table changes when a remembered building is finished or destroyed.
        val knownEnemyDropoffs: Map[Int, Vector[EntityId]] =
          knownEntities.toVector
            .collect:
              case (id, base) if base.owner != playerId && base.spec.isDropoff && !knownConstruction.contains(id) =>
                base.owner.value -> EntityId(id)
            .groupMap(_._1)(_._2)
        val knownDropoffs: IntMap[Vector[EntityId]] =
          state.dropoffs.filter((ownerId, _) => ownerId == playerId.value) ++ knownEnemyDropoffs
        // A geyser must not give away what happened to its refinery out of the player's sight.
        val knownResources: IntMap[ResourceNode] =
          state.resources.map: (id, node) =>
            val visibleRefinery: Option[EntityId] =
              node.refineryId.filter(refinery => visibleEntities.contains(refinery.value))
            def rememberedRefinery: Option[EntityId] =
              state.entities
                .get(id)
                .flatMap(geyser => PlayerKnowledge.refineryAt(inFog, geyser.transform.position))
                .map((refineryId, _) => EntityId(refineryId))
            end rememberedRefinery
            id -> node.copy(refineryId = visibleRefinery.orElse(rememberedRefinery))
        val visiblePlayers: IntMap[PlayerState] =
          state.players.map: (ownerId, player) =>
            if ownerId == playerId.value then ownerId -> player
            else ownerId -> player.copy(buildingCount = 0)
        state.copy(
          players = visiblePlayers,
          entities = knownEntities,
          vitals = state.vitals.filter((id, _) => visibleEntities.contains(id)) ++
            inFog.map((id, remembered) => id -> remembered.vitals),
          velocities = state.velocities.filter((id, _) => visibleEntities.contains(id)),
          orders = state.orders.filter((id, _) => visibleEntities.contains(id)),
          resources = knownResources,
          underConstruction = knownConstruction,
          dropoffs = knownDropoffs,
          buildings = IntMap.from(knownBuildings),
          rememberedBuildings = state.rememberedBuildings.filter((id, _) => id == playerId.value),
        )
  end forPlayer

end FogView
