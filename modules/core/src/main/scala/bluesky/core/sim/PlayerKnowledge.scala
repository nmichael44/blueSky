package bluesky.core.sim

import bluesky.core.math.Vec2
import bluesky.core.model.*
import bluesky.core.world.{ FlowField, StaticMap, VisionGrid }
import scala.collection.immutable.{ BitSet, IntMap }

/** What a player can tell about the ground: the terrain, their own buildings, the enemy buildings they see, and those
  * in the fog of war that they saw before, the way they last saw them.
  *
  * Building commands are judged by this alone, so that a refused one never reveals a building that was never seen, or
  * whether a remembered one still stands.
  */
object PlayerKnowledge:
  /** `GameState.dynamicBlocked`, but with the enemy buildings in the fog of war as `player` remembers them. */
  def blockedTiles(state: GameState, map: StaticMap, player: PlayerId): BitSet =
    val seen: BitSet =
      state.entities.valuesIterator
        .filter(isHiddenBuilding(state, player, _))
        .foldLeft(state.dynamicBlocked): (blocked, base) =>
          Reducer.clearFootprint(blocked, map, anchorOf(base), base.spec.footprintTiles)
    buildingsInFog(state, player).valuesIterator.foldLeft(seen): (blocked, remembered) =>
      Reducer.markFootprint(blocked, map, anchorOf(remembered.base), remembered.base.spec.footprintTiles)
  end blockedTiles

  /** The enemy buildings that `player` saw before but does not see now, by entity id. */
  def buildingsInFog(state: GameState, player: PlayerId): IntMap[RememberedBuilding] =
    state.fogOfWar.get(player.value) match
      case None => IntMap.empty
      case Some(vision) =>
        state.rememberedBuildings
          .getOrElse(player.value, IntMap.empty)
          .filter((_, remembered) => !vision.isPositionVisible(remembered.base.transform.position))
  end buildingsInFog

  /** The refinery among `buildings` that stands on the geyser at `geyserPosition`, with its entity id. */
  def refineryAt(buildings: IntMap[RememberedBuilding], geyserPosition: Vec2): Option[(Int, RememberedBuilding)] =
    buildings.find: (_, remembered) =>
      remembered.base.spec.isRefinery && remembered.base.transform.position == geyserPosition
  end refineryAt

  /** The enemy buildings `player` has seen, given what they see now. Those in sight are recorded as they are. One in
    * the fog of war is only forgotten when it is gone and the player sees a part of the ground it stood on.
    */
  private[sim] def updateMemory(
    state: GameState,
    player: PlayerId,
    vision: VisionGrid,
  ): IntMap[RememberedBuilding] =
    var memory: IntMap[RememberedBuilding] =
      state.rememberedBuildings
        .getOrElse(player.value, IntMap.empty)
        .filter((id, remembered) => state.entities.contains(id) || !isGroundVisible(vision, remembered.base))
    state.entities.foreach: (id, base) =>
      if isEnemyBuilding(player, base) && vision.isPositionVisible(base.transform.position) then
        state.vitals.get(id).foreach: vitals =>
          memory = memory.updated(id, RememberedBuilding(base, vitals, state.underConstruction.get(id)))
    memory
  end updateMemory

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
    nearestSideTile(state, map, player, from, site).isDefined
  end canReach

  /** The next tile on the shortest way to the tile `to` that `player` knows of. */
  private[sim] def nextTileTo(
    state: GameState,
    map: StaticMap,
    player: PlayerId,
    from: Vec2,
    to: TileCoord,
  ): Option[TileCoord] =
    FlowField.compute(map, blockedTiles(state, map, player), to).nextTileFrom(map.worldToTile(from))
  end nextTileTo

  /** The tile next to `site` with the shortest way from `from`, or `None` when `player` knows of no way. A start inside
    * a building counts as just outside it.
    */
  private[sim] def nearestSideTile(
    state: GameState,
    map: StaticMap,
    player: PlayerId,
    from: Vec2,
    site: ConstructionPhase.Site,
  ): Option[TileCoord] =
    val distances: FlowField = FlowField.compute(map, blockedTiles(state, map, player), map.worldToTile(from))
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

  private def isEnemyBuilding(player: PlayerId, base: EntityBase): Boolean =
    base.spec.isBuilding && !base.owner.isNeutral && base.owner != player
  end isEnemyBuilding

  private def isHiddenBuilding(state: GameState, player: PlayerId, base: EntityBase): Boolean =
    isEnemyBuilding(player, base) &&
      state.fogOfWar.get(player.value).exists(!_.isPositionVisible(base.transform.position))
  end isHiddenBuilding

  private def isGroundVisible(vision: VisionGrid, building: EntityBase): Boolean =
    val anchor: TileCoord = anchorOf(building)
    val offsets: Range = 0 until building.spec.footprintTiles
    offsets.exists(dy => offsets.exists(dx => vision.isVisible(anchor.x + dx, anchor.y + dy)))
  end isGroundVisible

  private def anchorOf(building: EntityBase): TileCoord =
    Reducer.buildingAnchorFromCenter(building.transform.position, building.spec.footprintTiles)
  end anchorOf

end PlayerKnowledge
