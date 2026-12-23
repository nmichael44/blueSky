package bluesky.core.world

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.math.HashCodes.HashPrime
import bluesky.core.model.{ EntityBase, EntityId }
import scala.collection.immutable.IntMap
import scala.collection.mutable.ArrayBuffer

/** Immutable coarse uniform spatial hash grid rebuilt deterministically per tick.
  *
  * Internally constructed using referentially transparent local mutable buffers and frozen into `IArray`.
  * Each cell stores raw entity IDs in strict ascending order.
  */
final class SpatialGrid private (
  val cols: Int,
  val rows: Int,
  val cellSize: Int,
  private val cells: IArray[IArray[Int]],
):
  import SpatialGrid.*

  def isEmpty: Boolean = cells.isEmpty

  /** Visits every entity whose bounding circle intersects `(center, radius)` without allocating result buffers.
    *
    * Calls `visitor.visit(rawId, base, distSq)` in deterministic cell `(cy, cx)` + ascending `rawId` order with
    * zero `Int`/`Fixed` boxing. Callers requiring strict global ascending `EntityId` order should use `queryRadius`.
    */
  def foreachInRadius(
    center: Vec2,
    radius: Fixed,
    entities: IntMap[EntityBase],
  )(visitor: RadiusVisitor): Unit =
    if !isEmpty && !radius.isNegative then
      val searchRadius: Fixed = radius + MaxIndexedEntityMargin
      val minCx: Int = clampCell((center.x - searchRadius).floorInt / cellSize, cols)
      val maxCx: Int = clampCell((center.x + searchRadius).floorInt / cellSize, cols)
      val minCy: Int = clampCell((center.y - searchRadius).floorInt / cellSize, rows)
      val maxCy: Int = clampCell((center.y + searchRadius).floorInt / cellSize, rows)

      var cy: Int = minCy
      while cy <= maxCy do
        val rowOffset: Int = cy * cols
        var cx: Int = minCx
        while cx <= maxCx do
          val bucket: IArray[Int] = cells(rowOffset + cx)
          val len: Int = bucket.length
          var i: Int = ZeroIndex
          while i < len do
            val rawId: Int = bucket(i)
            entities.get(rawId) match
              case Some(base) =>
                val combinedRadius: Fixed = radius + base.transform.radius
                val distSq: Fixed = base.transform.position.distanceSquaredTo(center)
                if distSq <= combinedRadius.squared then
                  visitor.visit(rawId, base, distSq)
              case None => ()
            i += IndexStep
          cx += IndexStep
        cy += IndexStep
  end foreachInRadius

  /** Returns all entities whose bounding circle intersects `(center, radius)` in ascending `EntityId` order. */
  def queryRadius(
    center: Vec2,
    radius: Fixed,
    entities: IntMap[EntityBase],
  ): Vector[EntityId] =
    if isEmpty || radius.isNegative then Vector.empty
    else
      val results = ArrayBuffer.empty[EntityId]
      foreachInRadius(center, radius, entities): (rawId, _, _) =>
        results += EntityId(rawId)
      results.sortInPlace()
      results.toVector
  end queryRadius

  override def equals(other: Any): Boolean =
    other match
      case that: SpatialGrid =>
        if cols != that.cols || rows != that.rows || cellSize != that.cellSize || cells.length != that.cells.length then
          false
        else
          var i: Int = ZeroIndex
          var same: Boolean = true
          while i < cells.length && same do
            same = cells(i).sameElements(that.cells(i))
            i += IndexStep
          same
      case _ =>
        false
  end equals

  override def hashCode(): Int =
    var h: Int = (cols * HashPrime + rows) * HashPrime + cellSize
    var i: Int = ZeroIndex
    while i < cells.length do
      val bucket: IArray[Int] = cells(i)
      var j: Int = ZeroIndex
      while j < bucket.length do
        h = h * HashPrime + bucket(j)
        j += IndexStep
      i += IndexStep
    h
  end hashCode

end SpatialGrid

object SpatialGrid:
  inline val DefaultCellSize = 4
  private inline val ZeroIndex = 0
  private inline val IndexStep = 1
  private inline val MaxEntityMarginTiles = 2

  private val MaxIndexedEntityMargin: Fixed = Fixed.fromInt(MaxEntityMarginTiles)
  private val EmptyBucket: IArray[Int] = IArray.empty[Int]

  /** Unboxed SAM callback for `foreachInRadius` (avoids `Int`/`Long` boxing of generic `Function3`). */
  trait RadiusVisitor:
    def visit(rawId: Int, base: EntityBase, distSq: Fixed): Unit
  end RadiusVisitor

  val Empty: SpatialGrid = SpatialGrid(ZeroIndex, ZeroIndex, DefaultCellSize, IArray.empty)

  /** Builds a frozen `SpatialGrid` from `entities` (iterating `IntMap` in deterministic ascending `EntityId` order). */
  def build(
    mapWidth: Int,
    mapHeight: Int,
    entities: IntMap[EntityBase],
    cellSize: Int = DefaultCellSize,
  ): SpatialGrid =
    require(mapWidth > ZeroIndex && mapHeight > ZeroIndex && cellSize > ZeroIndex)
    val cols: Int = (mapWidth + cellSize - IndexStep) / cellSize
    val rows: Int = (mapHeight + cellSize - IndexStep) / cellSize
    val totalCells: Int = cols * rows
    val buckets: Array[ArrayBuffer[Int] | Null] = new Array[ArrayBuffer[Int] | Null](totalCells)

    entities.foreach: (rawId, base) =>
      val cx: Int = clampCell(base.transform.position.x.floorInt / cellSize, cols)
      val cy: Int = clampCell(base.transform.position.y.floorInt / cellSize, rows)
      val cellIdx: Int = cy * cols + cx
      val existing: ArrayBuffer[Int] | Null = buckets(cellIdx)
      if existing eq null then
        val fresh = ArrayBuffer(rawId)
        buckets(cellIdx) = fresh
      else
        existing += rawId

    val frozenCells: Array[IArray[Int]] = new Array[IArray[Int]](totalCells)
    var i: Int = ZeroIndex
    while i < totalCells do
      val buf: ArrayBuffer[Int] | Null = buckets(i)
      frozenCells(i) =
        if buf eq null then EmptyBucket
        else IArray.unsafeFromArray(buf.toArray)
      i += IndexStep

    SpatialGrid(cols, rows, cellSize, IArray.unsafeFromArray(frozenCells))
  end build

  private def clampCell(coord: Int, limit: Int): Int =
    if coord < ZeroIndex then ZeroIndex
    else if coord >= limit then limit - IndexStep
    else coord
  end clampCell

end SpatialGrid
