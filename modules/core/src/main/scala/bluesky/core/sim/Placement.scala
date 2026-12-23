package bluesky.core.sim

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.*
import bluesky.core.world.StaticMap
import scala.collection.immutable.{ BitSet, IntMap }

/** Where buildings may go: on free, buildable ground. A refinery goes exactly on a geyser, and every other building
  * has to stay clear of resource nodes.
  */
object Placement:
  // A geyser takes up the same square as the refinery that goes on it, so nothing can be built too close to it.
  private inline val GeyserTiles = 3
  private inline val SingleTile = 1

  private val GeyserHalfSpan: Fixed = Fixed.fromRatio(GeyserTiles.toLong, 2L)

  /** Whether `spec` can be built with its top-left tile at `anchor`. */
  def canPlace(state: GameState, map: StaticMap, spec: UnitSpec, anchor: TileCoord): Boolean =
    canPlace(state.dynamicBlocked, state.resources, state.entities, map, spec, anchor)
  end canPlace

  private[sim] def canPlace(
    dynamicBlocked: BitSet,
    resources: IntMap[ResourceNode],
    entities: IntMap[EntityBase],
    map: StaticMap,
    spec: UnitSpec,
    anchor: TileCoord,
  ): Boolean =
    Reducer.canPlaceFootprint(dynamicBlocked, map, anchor, spec.footprintTiles) && (
      if spec.isRefinery then geyserAt(resources, entities, anchor, spec.footprintTiles).isDefined
      else isClearOfResources(resources, entities, anchor, spec.footprintTiles)
    )
  end canPlace

  /** Whether no resource node takes up any part of the tile at `(tx, ty)`. */
  def isTileClearOfResources(state: GameState, tx: Int, ty: Int): Boolean =
    isClearOfResources(state.resources, state.entities, TileCoord(tx, ty), SingleTile)
  end isTileClearOfResources

  /** The geyser that a refinery at `anchor` would stand on. */
  private[sim] def geyserAt(
    resources: IntMap[ResourceNode],
    entities: IntMap[EntityBase],
    anchor: TileCoord,
    footprint: Int,
  ): Option[EntityId] =
    resources.iterator
      .collectFirst:
        case (rawId, node)
            if node.kind == ResourceKind.Gas &&
              entities
                .get(rawId)
                .exists(base => Reducer.buildingAnchorFromCenter(base.transform.position, footprint) == anchor) =>
          EntityId(rawId)
  end geyserAt

  /** Aligns a geyser with the tile grid, so that a refinery can stand exactly on it. */
  private[sim] def snapGeyser(position: Vec2): Vec2 =
    Reducer.footprintCenter(Reducer.buildingAnchorFromCenter(position, GeyserTiles), GeyserTiles)
  end snapGeyser

  private def isClearOfResources(
    resources: IntMap[ResourceNode],
    entities: IntMap[EntityBase],
    anchor: TileCoord,
    footprint: Int,
  ): Boolean =
    val center: Vec2 = Reducer.footprintCenter(anchor, footprint)
    val halfSpan: Fixed = Fixed.fromRatio(footprint.toLong, 2L)
    !resources.exists: (rawId, node) =>
      entities.get(rawId).exists: base =>
        val nodeHalfSpan: Fixed = if node.kind == ResourceKind.Gas then GeyserHalfSpan else base.transform.radius
        val minDistance: Fixed = halfSpan + nodeHalfSpan
        (center.x - base.transform.position.x).abs < minDistance &&
        (center.y - base.transform.position.y).abs < minDistance
  end isClearOfResources

end Placement
