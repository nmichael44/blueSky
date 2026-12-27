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
  private inline val SmallUnitRadiusNum = 3L
  private inline val SmallUnitRadiusDen = 8L
  private inline val WideUnitRadiusNum = 3L
  private inline val WideUnitRadiusDen = 4L

  private val SmallUnitRadius: Fixed = Fixed.fromRatio(SmallUnitRadiusNum, SmallUnitRadiusDen)
  private val WideUnitRadius: Fixed = Fixed.fromRatio(WideUnitRadiusNum, WideUnitRadiusDen)

  /** The tiles under the buildings that `player` knows of. */
  def blockedTiles(state: GameState, map: StaticMap, player: PlayerId): BitSet =
    val blocked: mutable.BitSet = new mutable.BitSet(map.width * map.height)
    knownBuildings(state, player).foreach(foreachTile(_, map)(blocked += _))
    BitSet.fromBitMaskNoCopy(blocked.toBitMask)
  end blockedTiles

  /** The tiles on which the ground units that hold their position, as far as `player` knows, leave no room for others.
    * Wide units (`radius > 0.5`) need more room than small ones.
    */
  def heldTiles(state: GameState, map: StaticMap, player: PlayerId, isForWide: Boolean): BitSet =
    val roomNeeded: Fixed = if isForWide then WideUnitRadius else SmallUnitRadius
    var held: BitSet = BitSet.empty
    state.orders.foreach: (rawId, queue) =>
      if queue.current.exists(_.tag == UnitOrder.HoldPositionTag) then
        state.entities.get(rawId).foreach: base =>
          if HoldingUnits.isHolding(rawId, base, state) && HoldingUnits.isKnownTo(player, base, state) then
            val at: Vec2 = base.transform.position
            val reach: Fixed = base.transform.radius + roomNeeded
            for
              y <- (at.y - reach).floorInt to (at.y + reach).floorInt
              x <- (at.x - reach).floorInt to (at.x + reach).floorInt
              if map.inBounds(x, y) && map.tileCenter(TileCoord(x, y)).distanceSquaredTo(at) < reach.squared
            do held += map.indexOf(x, y)
    held
  end heldTiles

  /** For each of `tiles` that a building covers as far as `player` knows, the footprint of that building. */
  def footprintsAt(state: GameState, player: PlayerId, tiles: Vector[TileCoord]): Map[TileCoord, Footprint] =
    if tiles.isEmpty then Map.empty
    else
      val footprints: Vector[Footprint] =
        knownBuildings(state, player).map(base => Footprint(anchorOf(base), base.spec.footprintTiles)).toVector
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
    state.buildings.foreach: (ownerId, ids) =>
      if isEnemy(player, PlayerId(ownerId)) then
        ids.foreach: id =>
          state.entityOf(id).foreach: base =>
            if vision.isPositionVisible(base.transform.position) || isTouched(state, player, base) then
              state.vitals.get(id.value).foreach: vitals =>
                val construction: Option[ConstructionState] = state.underConstruction.get(id.value)
                memory = memory.updated(id.value, RememberedBuilding(base, vitals, construction))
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

  /** All buildings that `player` knows of. `rememberedBuildings` also has the enemy buildings in sight, as of the end of
    * the last tick. Without a fog of war, a player knows of everything.
    */
  private def knownBuildings(state: GameState, player: PlayerId): Iterator[EntityBase] =
    if state.fogOfWar.contains(player.value) then
      val enemies: Iterator[EntityBase] =
        state.rememberedBuildings.getOrElse(player.value, IntMap.empty).valuesIterator.map(_.base)
      standingBuildings(state, ownerId => !isEnemy(player, ownerId)) ++ enemies
    else standingBuildings(state, _ => true)
  end knownBuildings

  private def standingBuildings(state: GameState, isIncluded: PlayerId => Boolean): Iterator[EntityBase] =
    for
      (ownerId, ids) <- state.buildings.iterator
      if isIncluded(PlayerId(ownerId))
      id <- ids.iterator
      base <- state.entityOf(id)
    yield base
  end standingBuildings

  private def isEnemy(player: PlayerId, owner: PlayerId): Boolean = !owner.isNeutral && owner != player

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
