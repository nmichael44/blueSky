package bluesky.core.model

import bluesky.core.math.Fixed
import bluesky.core.world.StaticMap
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
  isResource: Boolean = false,
):
  def isBuilding: Boolean = footprintTiles > 0
end UnitSpec

object UnitSpec:
  private inline val ResourceUnitKindId = -1
  private inline val ResourceRadiusNum = 3L
  private inline val ResourceRadiusDen = 5L

  val Resource: UnitSpec = UnitSpec(
    kind = UnitKindId(ResourceUnitKindId),
    name = "Resource",
    maxHp = Fixed.Zero,
    moveSpeed = Fixed.Zero,
    radius = Fixed.fromRatio(ResourceRadiusNum, ResourceRadiusDen),
    supplyCost = 0,
    layer = MovementLayer.Ground,
    sightRange = Fixed.Zero,
    isResource = true,
  )
end UnitSpec

final case class GameRules(
  unitSpecs: IntMap[UnitSpec],
  map: StaticMap = StaticMap.DefaultArena,
):
  def specOf(kind: UnitKindId): Option[UnitSpec] = unitSpecs.get(kind.value)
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
