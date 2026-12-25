package bluesky.core.sim

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.*
import bluesky.core.world.{ FlowField, Footprint, StaticMap, VisionGrid }
import scala.collection.immutable.{ BitSet, IntMap }
import scala.collection.mutable

/** What a player can tell about the ground: the terrain, their own buildings, the enemy buildings they see, and those
  * in the fog of war that they saw before, the way they last saw them.
  *
  * Building commands are judged by this alone, so that a refused one never reveals a building that was never seen, or
  * whether a remembered one still stands. Units find their way by it for the same reason (`MovementPhase`).
  */
object PlayerKnowledge:
  /** `GameState.dynamicBlocked`, but with the enemy buildings in the fog of war as `player` remembers them. */
  def blockedTiles(state: GameState, map: StaticMap, player: PlayerId): BitSet =
    val hidden: Vector[EntityBase] = state.entities.valuesIterator.filter(isHiddenBuilding(state, player, _)).toVector
    val remembered: IntMap[RememberedBuilding] = buildingsInFog(state, player)
    if hidden.isEmpty && remembered.isEmpty then state.dynamicBlocked
    else
      val blocked: mutable.BitSet = mutable.BitSet.fromBitMaskNoCopy(state.dynamicBlocked.toBitMask)
      hidden.foreach(foreachTile(_, map)(blocked -= _))
      remembered.valuesIterator.foreach(building => foreachTile(building.base, map)(blocked += _))
      BitSet.fromBitMaskNoCopy(blocked.toBitMask)
  end blockedTiles

  /** For each of `tiles` that a building covers as far as `player` knows, the footprint of that building. */
  def footprintsAt(state: GameState, player: PlayerId, tiles: Vector[TileCoord]): Map[TileCoord, Footprint] =
    if tiles.isEmpty then Map.empty
    else
      val standing: Iterator[EntityBase] =
        state.entities.valuesIterator.filter(base => base.spec.isBuilding && !isHiddenBuilding(state, player, base))
      val remembered: Iterator[EntityBase] = buildingsInFog(state, player).valuesIterator.map(_.base)
      val footprints: Vector[Footprint] =
        (standing ++ remembered).map(base => Footprint(anchorOf(base), base.spec.footprintTiles)).toVector
      tiles.flatMap(tile => footprints.find(_.contains(tile)).map(tile -> _)).toMap
  end footprintsAt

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

  /** The enemy buildings `player` has discovered, given what they see now. Those in sight are recorded as they are. One
    * in the fog of war is only forgotten when it is gone and the player sees a part of the ground it stood on.
    *
    * A ground unit also discovers what it walks into. Otherwise it would push on forever against a building that it
    * cannot see, for example at the upper end of a ramp.
    */
  private[sim] def updateMemory(
    state: GameState,
    player: PlayerId,
    vision: VisionGrid,
  ): IntMap[RememberedBuilding] =
    var memory: IntMap[RememberedBuilding] =
      state.rememberedBuildings
        .getOrElse(player.value, IntMap.empty)
        .filter: (id, remembered) =>
          state.entities.contains(id) || !isGroundKnown(state, player, vision, remembered.base)
    state.entities.foreach: (id, base) =>
      if isEnemyBuilding(player, base) &&
        (vision.isPositionVisible(base.transform.position) || isTouched(state, player, base))
      then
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

  private def isGroundKnown(state: GameState, player: PlayerId, vision: VisionGrid, building: EntityBase): Boolean =
    val anchor: TileCoord = anchorOf(building)
    val offsets: Range = 0 until building.spec.footprintTiles
    offsets.exists(dy => offsets.exists(dx => vision.isVisible(anchor.x + dx, anchor.y + dy))) ||
    isTouched(state, player, building)
  end isGroundKnown

  /** Whether a ground unit of `player` is no more than one step away from the walls of `building`. */
  private def isTouched(state: GameState, player: PlayerId, building: EntityBase): Boolean =
    val center: Vec2 = building.transform.position
    val footprint: Fixed = Fixed.fromInt(building.spec.footprintTiles)
    val halfSpan: Fixed = Fixed.fromRatio(building.spec.footprintTiles.toLong, 2L)
    var touched: Boolean = false
    state.spatialGrid.foreachInRadius(center, footprint + Fixed.One, state.entities): (_, other, _) =>
      if !touched && other.owner == player && other.spec.layer == MovementLayer.Ground then
        val reach: Fixed = halfSpan + other.transform.radius + other.spec.maxStepPerTick
        val offset: Vec2 = other.transform.position - center
        touched = other.spec.moveSpeed.isPositive && offset.x.abs <= reach && offset.y.abs <= reach
    touched
  end isTouched

  private def foreachTile(building: EntityBase, map: StaticMap)(f: Int => Unit): Unit =
    val anchor: TileCoord = anchorOf(building)
    for
      y <- anchor.y until anchor.y + building.spec.footprintTiles
      x <- anchor.x until anchor.x + building.spec.footprintTiles
      if map.inBounds(x, y)
    do f(map.indexOf(x, y))
  end foreachTile

  private def anchorOf(building: EntityBase): TileCoord =
    Reducer.buildingAnchorFromCenter(building.transform.position, building.spec.footprintTiles)
  end anchorOf

end PlayerKnowledge
