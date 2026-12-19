package bluesky.core.model

import bluesky.core.math.Fixed
import bluesky.core.world.{ StaticMap, VisionGrid }
import scala.collection.immutable.IntMap

final case class UnitSpec(
  kind: UnitKindId,
  name: String,
  maxHp: Fixed,
  moveSpeed: Fixed,
  radius: Fixed,
  supplyCost: Int,
  layer: MovementLayer,
  mineralCost: Int = 0,
  gasCost: Int = 0,
  buildTicks: Int = 0,
  supplyProvided: Int = 0,
  footprintTiles: Int = 0,
  isDropoff: Boolean = false,
  isWorker: Boolean = false,
  prerequisites: Vector[UnitKindId] = Vector.empty,
  trainableKinds: Vector[UnitKindId] = Vector.empty,
  weapon: Option[WeaponSpec] = None,
  sightRange: Fixed = Fixed.fromInt(8),
):
  private inline val ZeroFootprint = 0

  def isBuilding: Boolean = footprintTiles > ZeroFootprint
end UnitSpec

final case class GameRules(
  unitSpecs: IntMap[UnitSpec],
  map: StaticMap = StaticMap.DefaultArena,
):
  private val sightMasks: IntMap[IArray[Int]] =
    val bySightRaw = scala.collection.mutable.HashMap.empty[Long, IArray[Int]]
    unitSpecs.foldLeft(IntMap.empty[IArray[Int]]):
      case (acc, (kindId, spec)) =>
        val mask: IArray[Int] =
          bySightRaw.getOrElseUpdate(spec.sightRange.raw, VisionGrid.rowHalfWidthsFor(spec.sightRange))
        if mask.isEmpty then acc else acc.updated(kindId, mask)

  def specOf(kind: UnitKindId): Option[UnitSpec] = unitSpecs.get(kind.value)

  def sightMaskOf(kind: UnitKindId): IArray[Int] =
    sightMasks.getOrElse(kind.value, IArray.emptyIntIArray)
  end sightMaskOf
end GameRules

object GameRules:
  val Empty: GameRules = GameRules(IntMap.empty, StaticMap.DefaultArena)

  def fromSpecs(specs: Seq[UnitSpec], map: StaticMap = StaticMap.DefaultArena): GameRules =
    val table: IntMap[UnitSpec] =
      specs.foldLeft(IntMap.empty[UnitSpec]): (acc, spec) =>
        acc.updated(spec.kind.value, spec)
    GameRules(table, map)
  end fromSpecs
end GameRules
