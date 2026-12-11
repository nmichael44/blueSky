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
    if x >= ZeroCoord && x < width && y >= ZeroCoord && y < height then cells(y * width + x)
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
    var i: Int = ZeroCoord
    while i < cells.length do
      h = h * HashPrime + cells(i).toInt
      i += StepOne
    h
  end hashCode

end VisionGrid

object VisionGrid:
  val Unexplored: Byte = 0
  val Shroud: Byte = 1
  val Visible: Byte = 2
  private inline val ZeroCoord = 0
  private inline val StepOne = 1
  private inline val HashPrime = 31

  given CanEqual[VisionGrid, VisionGrid] = CanEqual.derived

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
        var i: Int = ZeroCoord
        while i < total do
          val v: Byte = prev.cells(i)
          buffer(i) = if v == Visible then Shroud else v
          i += StepOne

    entities.foreach: (_, base) =>
      if base.owner == owner then
        val sight: Fixed = rules.specOf(base.kind).map(_.sightRange).getOrElse(Fixed.Zero)
        if sight.isPositive then
          val rInt: Int = sight.ceilInt
          val rSq: Fixed = sight.squared
          val minX: Int = math.max(ZeroCoord, base.transform.position.x.floorInt - rInt)
          val maxX: Int = math.min(mapWidth - StepOne, base.transform.position.x.floorInt + rInt)
          val minY: Int = math.max(ZeroCoord, base.transform.position.y.floorInt - rInt)
          val maxY: Int = math.min(mapHeight - StepOne, base.transform.position.y.floorInt + rInt)

          var ty: Int = minY
          while ty <= maxY do
            val dy: Fixed = (Fixed.fromInt(ty) + Fixed.Half) - base.transform.position.y
            val dySq: Fixed = dy.squared
            val rowOffset: Int = ty * mapWidth
            var tx: Int = minX
            while tx <= maxX do
              val dx: Fixed = (Fixed.fromInt(tx) + Fixed.Half) - base.transform.position.x
              if (dx.squared + dySq) <= rSq then
                buffer(rowOffset + tx) = Visible
              tx += StepOne
            ty += StepOne

    VisionGrid(mapWidth, mapHeight, IArray.unsafeFromArray(buffer))
  end update

end VisionGrid
