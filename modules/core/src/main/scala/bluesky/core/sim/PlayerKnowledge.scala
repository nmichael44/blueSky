package bluesky.core.sim

import bluesky.core.math.Vec2
import bluesky.core.model.*
import bluesky.core.world.{ FlowField, StaticMap }
import scala.collection.immutable.BitSet

/** What a player can tell about the ground: the terrain and all buildings, except enemy ones in the fog of war.
  *
  * Building commands are judged by this alone, so that a refused one never reveals a hidden building.
  */
object PlayerKnowledge:
  /** `GameState.dynamicBlocked` without the tiles of enemy buildings that `player` does not see. */
  def blockedTiles(state: GameState, map: StaticMap, player: PlayerId): BitSet =
    state.entities.valuesIterator
      .filter(isHiddenBuilding(state, player, _))
      .foldLeft(state.dynamicBlocked): (blocked, base) =>
        val footprint: Int = base.spec.footprintTiles
        val anchor: TileCoord = Reducer.buildingAnchorFromCenter(base.transform.position, footprint)
        Reducer.clearFootprint(blocked, map, anchor, footprint)
  end blockedTiles

  /** Whether `spec` can be built at `anchor` as far as `player` knows. */
  def canPlace(state: GameState, map: StaticMap, spec: UnitSpec, anchor: TileCoord, player: PlayerId): Boolean =
    Placement.canPlace(blockedTiles(state, map, player), state.resources, state.entities, map, spec, anchor)
  end canPlace

  /** Whether there is a way on the ground from `from` to the walls of `site`, as far as `player` knows. */
  private[sim] def canReach(
    state: GameState,
    map: StaticMap,
    player: PlayerId,
    from: Vec2,
    site: ConstructionPhase.Site,
  ): Boolean =
    nearestSideTile(map, blockedTiles(state, map, player), from, site).isDefined
  end canReach

  /** The next tile on the shortest way to the walls of `site` that `player` knows of. */
  private[sim] def nextTileTo(
    state: GameState,
    map: StaticMap,
    player: PlayerId,
    from: Vec2,
    site: ConstructionPhase.Site,
  ): Option[TileCoord] =
    val blocked: BitSet = blockedTiles(state, map, player)
    nearestSideTile(map, blocked, from, site)
      .flatMap(side => FlowField.compute(map, blocked, side).nextTileFrom(map.worldToTile(from)))
  end nextTileTo

  /** The tile next to `site` with the shortest way from `from`. A start inside a building counts as just outside it. */
  private def nearestSideTile(
    map: StaticMap,
    blocked: BitSet,
    from: Vec2,
    site: ConstructionPhase.Site,
  ): Option[TileCoord] =
    val distances: FlowField = FlowField.compute(map, blocked, map.worldToTile(from))
    val offsets: Range = -1 to site.footprint
    val sides: Seq[TileCoord] =
      for
        dy <- offsets
        dx <- offsets
        if dx == -1 || dy == -1 || dx == site.footprint || dy == site.footprint
        tile = TileCoord(site.anchor.x + dx, site.anchor.y + dy)
        if distances.isReachable(tile)
      yield tile
    sides.minByOption(distances.distanceAt)
  end nearestSideTile

  private def isHiddenBuilding(state: GameState, player: PlayerId, base: EntityBase): Boolean =
    base.spec.isBuilding && !base.owner.isNeutral && base.owner != player &&
      state.fogOfWar.get(player.value).exists(!_.isPositionVisible(base.transform.position))
  end isHiddenBuilding

end PlayerKnowledge
