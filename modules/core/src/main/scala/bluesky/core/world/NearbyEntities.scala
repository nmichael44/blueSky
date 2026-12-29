package bluesky.core.world

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.{ EntityBase, PlayerId }
import bluesky.core.util.IntMapOps.*
import scala.collection.immutable.IntMap

/** The entities of one frozen `GameState` in flat arrays, ordered by the cells of its `SpatialGrid`.
  *
  * Visits the same entities in the same order as `SpatialGrid.foreachInRadius`, which looks up each entity in the
  * cells around the center every time. Here each one is looked up only once. After that a query reads positions and
  * radii that lie next to each other in memory, and only touches the entities it finds.
  *
  * The cells are those of the grid, which is as old as the last `SpatialPhase`. The positions are the current ones.
  */
final class NearbyEntities private (
  cols: Int,
  rows: Int,
  cellSize: Int,
  // Where the entities of each cell start in the arrays below, followed by where those of the last cell end.
  cellStarts: IArray[Int],
  ids: IArray[Int],
  bases: IArray[EntityBase],
  // Raw `Fixed` values.
  xs: IArray[Long],
  ys: IArray[Long],
  radii: IArray[Long],
  owners: IArray[Int],
  // The players with entities in each cell, as a set of `playerBit`s.
  cellPlayers: IArray[Int],
):
  import NearbyEntities.*

  /** Visits every entity whose bounding circle intersects `(center, radius)`, in the order of the cells `(cy, cx)` and
    * by ascending id within each.
    */
  def foreachInRadius(center: Vec2, radius: Fixed)(visitor: SpatialGrid.RadiusVisitor): Unit =
    foreachCellRow(center, radius): (firstCell, lastCell) =>
      // The cells of a row follow each other, and so do their entities.
      val end: Int = cellStarts(lastCell + 1)
      var i: Int = cellStarts(firstCell)
      while i < end do
        visitIfInRadius(i, center, radius, visitor)
        i += 1
  end foreachInRadius

  /** Like `foreachInRadius`, but only visits the entities of other players than `owner`, and no neutral ones. Skips
    * cells without any, as most units are surrounded by their own.
    */
  def foreachEnemyInRadius(owner: PlayerId, center: Vec2, radius: Fixed)(visitor: SpatialGrid.RadiusVisitor): Unit =
    val ownerId: Int = owner.value
    val enemyBits: Int = if hasOwnBit(ownerId) then ~playerBit(ownerId) else AllPlayers
    foreachCellRow(center, radius): (firstCell, lastCell) =>
      var cell: Int = firstCell
      while cell <= lastCell do
        if (cellPlayers(cell) & enemyBits) != 0 then
          val end: Int = cellStarts(cell + 1)
          var i: Int = cellStarts(cell)
          while i < end do
            val otherId: Int = owners(i)
            if otherId != ownerId && !PlayerId(otherId).isNeutral then visitIfInRadius(i, center, radius, visitor)
            i += 1
        cell += 1
  end foreachEnemyInRadius

  private inline def foreachCellRow(center: Vec2, radius: Fixed)(inline visitRow: (Int, Int) => Unit): Unit =
    if cols > 0 && !radius.isNegative then
      val reach: Fixed = radius + SpatialGrid.MaxIndexedEntityMargin
      val minCx: Int = SpatialGrid.clampCell((center.x - reach).floorInt / cellSize, cols)
      val maxCx: Int = SpatialGrid.clampCell((center.x + reach).floorInt / cellSize, cols)
      val maxCy: Int = SpatialGrid.clampCell((center.y + reach).floorInt / cellSize, rows)
      var cy: Int = SpatialGrid.clampCell((center.y - reach).floorInt / cellSize, rows)
      while cy <= maxCy do
        visitRow(cy * cols + minCx, cy * cols + maxCx)
        cy += 1
  end foreachCellRow

  private def visitIfInRadius(i: Int, center: Vec2, radius: Fixed, visitor: SpatialGrid.RadiusVisitor): Unit =
    val dx: Fixed = Fixed.fromRaw(xs(i)) - center.x
    val dy: Fixed = Fixed.fromRaw(ys(i)) - center.y
    val distSq: Fixed = dx.squared + dy.squared
    val combinedRadius: Fixed = radius + Fixed.fromRaw(radii(i))
    if distSq <= combinedRadius.squared then visitor.visit(ids(i), bases(i), distSq)
  end visitIfInRadius

end NearbyEntities

object NearbyEntities:
  private inline val AllPlayers = -1
  private inline val MaxOwnBit = 30
  private inline val SharedBit = 31

  private def hasOwnBit(playerId: Int): Boolean = playerId >= 0 && playerId <= MaxOwnBit

  /** Players with a higher id share one bit. Their cells are never skipped. */
  private def playerBit(playerId: Int): Int = 1 << (if hasOwnBit(playerId) then playerId else SharedBit)

  /** Leaves out what is in `grid` but no longer in `entities`, and what has been added since `grid` was built. */
  def of(grid: SpatialGrid, entities: IntMap[EntityBase]): NearbyEntities =
    val cells: IArray[IArray[Int]] = grid.cells
    val cellStarts: Array[Int] = new Array[Int](cells.length + 1)
    var c: Int = 0
    var capacity: Int = 0
    while c < cells.length do
      capacity += cells(c).length
      c += 1

    val ids: Array[Int] = new Array[Int](capacity)
    val bases: Array[EntityBase] = new Array[EntityBase](capacity)
    val xs: Array[Long] = new Array[Long](capacity)
    val ys: Array[Long] = new Array[Long](capacity)
    val radii: Array[Long] = new Array[Long](capacity)
    val owners: Array[Int] = new Array[Int](capacity)
    val cellPlayers: Array[Int] = new Array[Int](cells.length)
    var count: Int = 0
    c = 0
    while c < cells.length do
      cellStarts(c) = count
      val cell: IArray[Int] = cells(c)
      var i: Int = 0
      while i < cell.length do
        val base: EntityBase | Null = entities.getOrNull(cell(i))
        if base ne null then
          ids(count) = cell(i)
          bases(count) = base
          xs(count) = base.transform.position.x.raw
          ys(count) = base.transform.position.y.raw
          radii(count) = base.transform.radius.raw
          owners(count) = base.owner.value
          if !base.owner.isNeutral then cellPlayers(c) |= playerBit(base.owner.value)
          count += 1
        i += 1
      c += 1
    cellStarts(cells.length) = count

    new NearbyEntities(
      cols = grid.cols,
      rows = grid.rows,
      cellSize = grid.cellSize,
      cellStarts = IArray.unsafeFromArray(cellStarts),
      ids = IArray.unsafeFromArray(ids),
      bases = IArray.unsafeFromArray(bases),
      xs = IArray.unsafeFromArray(xs),
      ys = IArray.unsafeFromArray(ys),
      radii = IArray.unsafeFromArray(radii),
      owners = IArray.unsafeFromArray(owners),
      cellPlayers = IArray.unsafeFromArray(cellPlayers),
    )
  end of
end NearbyEntities
