package bluesky.core.world

import bluesky.core.math.Fixed
import bluesky.core.model.{ EntityBase, GameRules, PlayerId }
import scala.collection.immutable.IntMap

/** Per-player immutable Fog of War grid (`Unexplored`, `Shroud`, `Visible`).
  *
  * Rebuilt purely via referentially transparent local `Array[Byte]` frozen to `IArray[Byte]`.
  * Completely independent per player, enabling lock-free parallel computation via CE3 `parTraverse`.
  */
final class VisionGrid private (
  val width: Int,
  val height: Int,
  private val cells: IArray[Byte],
):
  import VisionGrid.*

  def visibilityAt(x: Int, y: Int): Byte =
    if x >= 0 && x < width && y >= 0 && y < height then cells(y * width + x)
    else Unexplored
  end visibilityAt

  def isVisible(x: Int, y: Int): Boolean = visibilityAt(x, y) == Visible
  def isExplored(x: Int, y: Int): Boolean = visibilityAt(x, y) != Unexplored

  override def equals(other: Any): Boolean =
    other match
      case that: VisionGrid =>
        width == that.width && height == that.height && cells.sameElements(that.cells)
      case _ =>
        false
  end equals

  override def hashCode(): Int =
    var h: Int = width * HashPrime + height
    var i: Int = 0
    while i < cells.length do
      h = h * HashPrime + cells(i).toInt
      i += 1
    h
  end hashCode

end VisionGrid

object VisionGrid:
  val Unexplored: Byte = 0
  val Shroud: Byte = 1
  val Visible: Byte = 2
  private inline val HashPrime = 31
  private inline val MaxStandardSightRadius = 16

  private val StandardRowHalfWidths: IArray[IArray[Int]] =
    val masks: Array[IArray[Int]] = new Array[IArray[Int]](MaxStandardSightRadius + 1)
    masks(0) = IArray.emptyIntIArray
    var r: Int = 1
    while r <= MaxStandardSightRadius do
      masks(r) = computeRowHalfWidths(Fixed.fromInt(r))
      r += 1
    IArray.unsafeFromArray(masks)

  /** Returns a shared circular row half-width mask indexed by `dy + r` (`dy` in `-r..r`). */
  def rowHalfWidthsFor(sightRange: Fixed): IArray[Int] =
    if !sightRange.isPositive then IArray.emptyIntIArray
    else
      val rInt: Int = sightRange.floorInt
      if rInt <= MaxStandardSightRadius && sightRange == Fixed.fromInt(rInt) then StandardRowHalfWidths(rInt)
      else computeRowHalfWidths(sightRange)
  end rowHalfWidthsFor

  private def computeRowHalfWidths(sightRange: Fixed): IArray[Int] =
    val rInt: Int = sightRange.floorInt
    val rSq: Fixed = sightRange.squared
    val halfWidths: Array[Int] = new Array[Int](2 * rInt + 1)
    var dy: Int = 0
    while dy <= rInt do
      val remSq: Fixed = rSq - Fixed.fromLong(dy.toLong * dy.toLong)
      val hw: Int = if remSq.isPositive then remSq.sqrt.floorInt else 0
      halfWidths(rInt - dy) = hw
      halfWidths(rInt + dy) = hw
      dy += 1
    IArray.unsafeFromArray(halfWidths)
  end computeRowHalfWidths

  /** Updates a player's visibility grid: demotes prior `Visible` -> `Shroud`, then reveals friendly sight circles. */
  def update(
    previous: Option[VisionGrid],
    mapWidth: Int,
    mapHeight: Int,
    owner: PlayerId,
    entities: IntMap[EntityBase],
    rules: GameRules,
  ): VisionGrid =
    val total: Int = mapWidth * mapHeight
    val buffer: Array[Byte] = new Array[Byte](total)

    previous.foreach: prev =>
      if prev.width == mapWidth && prev.height == mapHeight then
        var i: Int = 0
        while i < total do
          val v: Byte = prev.cells(i)
          buffer(i) = if v == Visible then Shroud else v
          i += 1

    entities.foreach: (_, base) =>
      if base.owner == owner then
        val mask: IArray[Int] = rules.sightMaskOf(base.kind)
        if mask.nonEmpty then
          val rInt: Int = (mask.length - 1) >>> 1
          val centerX: Int = base.transform.position.x.floorInt
          val centerY: Int = base.transform.position.y.floorInt
          val minY: Int = math.max(0, centerY - rInt)
          val maxY: Int = math.min(mapHeight - 1, centerY + rInt)
          val maskBase: Int = rInt - centerY

          var ty: Int = minY
          while ty <= maxY do
            val hw: Int = mask(ty + maskBase)
            val startX: Int = math.max(0, centerX - hw)
            val endX: Int = math.min(mapWidth - 1, centerX + hw)
            if startX <= endX then
              val rowOffset: Int = ty * mapWidth
              java.util.Arrays.fill(buffer, rowOffset + startX, rowOffset + endX + 1, Visible)
            ty += 1

    VisionGrid(mapWidth, mapHeight, IArray.unsafeFromArray(buffer))
  end update

end VisionGrid
