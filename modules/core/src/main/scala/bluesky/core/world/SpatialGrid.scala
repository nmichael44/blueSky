package bluesky.core.world

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.math.HashCodes.HashPrime
import bluesky.core.model.{ EntityBase, EntityId }
import bluesky.core.util.IntMapOps.*
import scala.collection.immutable.IntMap
import scala.collection.mutable

/** Immutable coarse uniform spatial hash grid rebuilt deterministically per tick.
  *
  * Internally constructed using referentially transparent local mutable buffers and frozen into `IArray`.
  * Each cell stores raw entity IDs in strict ascending order.
  */
final class SpatialGrid private (
  val cols: Int,
  val rows: Int,
  val cellSize: Int,
  private[world] val cells: IArray[IArray[Int]],
):
  import SpatialGrid.*

  def isEmpty: Boolean = cells.isEmpty

  /** Visits every entity whose bounding circle intersects `(center, radius)` without allocating result buffers.
    *
    * Calls `visitor.visit(rawId, base, distSq)` in deterministic cell `(cy, cx)` + ascending `rawId` order with
    * zero `Int`/`Fixed` boxing. Callers requiring strict global ascending `EntityId` order should use `queryRadius`.
    *
    * Phases that ask for many units use `GameState.nearby` instead, which is faster.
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
          var i: Int = 0
          while i < len do
            val rawId: Int = bucket(i)
            val base: EntityBase | Null = entities.getOrNull(rawId)
            if base ne null then
              val combinedRadius: Fixed = radius + base.transform.radius
              val distSq: Fixed = base.transform.position.distanceSquaredTo(center)
              if distSq <= combinedRadius.squared then
                visitor.visit(rawId, base, distSq)
            i += 1
          cx += 1
        cy += 1
  end foreachInRadius

  /** Returns all entities whose bounding circle intersects `(center, radius)` in ascending `EntityId` order. */
  def queryRadius(
    center: Vec2,
    radius: Fixed,
    entities: IntMap[EntityBase],
  ): Vector[EntityId] =
    if isEmpty || radius.isNegative then Vector.empty
    else
      val rawIds: mutable.ArrayBuilder.ofInt = new mutable.ArrayBuilder.ofInt
      foreachInRadius(center, radius, entities): (rawId, _, _) =>
        rawIds += rawId
      val arr: Array[Int] = rawIds.result()
      if arr.isEmpty then Vector.empty
      else
        java.util.Arrays.sort(arr)
        val builder = Vector.newBuilder[EntityId]
        builder.sizeHint(arr.length)
        var i: Int = 0
        while i < arr.length do
          builder += EntityId(arr(i))
          i += 1
        builder.result()
  end queryRadius

  override def equals(other: Any): Boolean =
    other match
      case that: SpatialGrid =>
        // `cells.length` is always `cols * rows` (enforced by the private constructor's only callers).
        if cols != that.cols || rows != that.rows || cellSize != that.cellSize then
          false
        else
          var i: Int = 0
          var same: Boolean = true
          while i < cells.length && same do
            same = cells(i).sameElements(that.cells(i))
            i += 1
          same
      case _ =>
        false
  end equals

  override def hashCode(): Int =
    var h: Int = (cols * HashPrime + rows) * HashPrime + cellSize
    var i: Int = 0
    while i < cells.length do
      val bucket: IArray[Int] = cells(i)
      h = h * HashPrime + bucket.length
      var j: Int = 0
      while j < bucket.length do
        h = h * HashPrime + bucket(j)
        j += 1
      i += 1
    h
  end hashCode

end SpatialGrid

object SpatialGrid:
  inline val DefaultCellSize = 4
  private inline val MaxEntityMarginTiles = 2

  private[world] val MaxIndexedEntityMargin: Fixed = Fixed.fromInt(MaxEntityMarginTiles)
  private val EmptyBucket: IArray[Int] = IArray.empty[Int]

  /** Unboxed SAM callback for `foreachInRadius` (avoids `Int`/`Long` boxing of generic `Function3`). */
  trait RadiusVisitor:
    def visit(rawId: Int, base: EntityBase, distSq: Fixed): Unit
  end RadiusVisitor

  val Empty: SpatialGrid = SpatialGrid(0, 0, DefaultCellSize, IArray.empty)

  /** Builds a frozen `SpatialGrid` from `entities` (iterating `IntMap` in deterministic ascending `EntityId` order). */
  def build(
    mapWidth: Int,
    mapHeight: Int,
    entities: IntMap[EntityBase],
    cellSize: Int = DefaultCellSize,
  ): SpatialGrid =
    require(mapWidth > 0 && mapHeight > 0 && cellSize > 0)
    val cols: Int = (mapWidth + cellSize - 1) / cellSize
    val rows: Int = (mapHeight + cellSize - 1) / cellSize
    val totalCells: Int = cols * rows
    val buckets: Array[mutable.ArrayBuilder.ofInt | Null] =
      new Array[mutable.ArrayBuilder.ofInt | Null](totalCells)

    entities.foreachEntry: (rawId, base) =>
      val cx: Int = clampCell(base.transform.position.x.floorInt / cellSize, cols)
      val cy: Int = clampCell(base.transform.position.y.floorInt / cellSize, rows)
      val cellIdx: Int = cy * cols + cx
      val existing: mutable.ArrayBuilder.ofInt | Null = buckets(cellIdx)
      if existing eq null then
        val fresh: mutable.ArrayBuilder.ofInt = new mutable.ArrayBuilder.ofInt
        fresh += rawId
        buckets(cellIdx) = fresh
      else
        existing += rawId

    val frozenCells: Array[IArray[Int]] = new Array[IArray[Int]](totalCells)
    var i: Int = 0
    while i < totalCells do
      val buf: mutable.ArrayBuilder.ofInt | Null = buckets(i)
      frozenCells(i) =
        if buf eq null then EmptyBucket
        else IArray.unsafeFromArray(buf.result())
      i += 1

    SpatialGrid(cols, rows, cellSize, IArray.unsafeFromArray(frozenCells))
  end build

  private[world] def clampCell(coord: Int, limit: Int): Int =
    if coord < 0 then 0
    else if coord >= limit then limit - 1
    else coord
  end clampCell

end SpatialGrid
