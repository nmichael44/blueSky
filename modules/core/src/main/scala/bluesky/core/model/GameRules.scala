package bluesky.core.model

import bluesky.core.math.Fixed
import bluesky.core.world.{ StaticMap, VisionGrid }
import scala.collection.immutable.IntMap

/** Static blueprint for a unit, building, or resource kind.
  *
  * `sightMask` is stored directly as an unboxed `IArray[Int]` (zero wrapper boxing) and compared by element value
  * in custom `equals`/`hashCode`. Keep `equals`/`hashCode` in sync if new fields are added (guarded by
  * `VisionGridSuite`'s `productArity` test).
  */
final case class UnitSpec(
  kind: UnitKindId,
  name: String,
  maxHp: Fixed,
  moveSpeed: Fixed,
  radius: Fixed,
  supplyCost: Int,
  layer: MovementLayer,
  mineralCost: Int,
  gasCost: Int,
  buildTicks: Int,
  supplyProvided: Int,
  footprintTiles: Int,
  isDropoff: Boolean,
  isWorker: Boolean,
  prerequisites: Vector[UnitKindId],
  trainableKinds: Vector[UnitKindId],
  weapon: Option[WeaponSpec],
  sightRange: Fixed,
  visionElevationBonus: Int,
  isResource: Boolean,
  isRefinery: Boolean,
  sightMask: IArray[Int],
) derives CanEqual:
  val isBuilding: Boolean = footprintTiles > 0
  val maxStepPerTick: Fixed = moveSpeed / Tick.TicksPerSecondFixed
  val maxStepPerTickSq: Fixed = maxStepPerTick.squared
  val attackReach: Fixed =
    weapon match
      case Some(w) => w.range + radius
      case None    => radius

  override def equals(other: Any): Boolean =
    other match
      case that: UnitSpec =>
        (this eq that) || (
          kind == that.kind &&
            name == that.name &&
            maxHp == that.maxHp &&
            moveSpeed == that.moveSpeed &&
            radius == that.radius &&
            supplyCost == that.supplyCost &&
            layer == that.layer &&
            mineralCost == that.mineralCost &&
            gasCost == that.gasCost &&
            buildTicks == that.buildTicks &&
            supplyProvided == that.supplyProvided &&
            footprintTiles == that.footprintTiles &&
            isDropoff == that.isDropoff &&
            isWorker == that.isWorker &&
            prerequisites == that.prerequisites &&
            trainableKinds == that.trainableKinds &&
            weapon == that.weapon &&
            sightRange == that.sightRange &&
            visionElevationBonus == that.visionElevationBonus &&
            isResource == that.isResource &&
            isRefinery == that.isRefinery &&
            sightMask.sameElements(that.sightMask)
        )
      case _ => false
  end equals

  override def hashCode(): Int =
    var h: Int = UnitSpec.HashPrime
    h = h * UnitSpec.HashPrime + kind.value
    h = h * UnitSpec.HashPrime + name.hashCode()
    h = h * UnitSpec.HashPrime + java.lang.Long.hashCode(maxHp.raw)
    h = h * UnitSpec.HashPrime + java.lang.Long.hashCode(moveSpeed.raw)
    h = h * UnitSpec.HashPrime + java.lang.Long.hashCode(radius.raw)
    h = h * UnitSpec.HashPrime + supplyCost
    h = h * UnitSpec.HashPrime + layer.tag
    h = h * UnitSpec.HashPrime + mineralCost
    h = h * UnitSpec.HashPrime + gasCost
    h = h * UnitSpec.HashPrime + buildTicks
    h = h * UnitSpec.HashPrime + supplyProvided
    h = h * UnitSpec.HashPrime + footprintTiles
    h = h * UnitSpec.HashPrime + java.lang.Boolean.hashCode(isDropoff)
    h = h * UnitSpec.HashPrime + java.lang.Boolean.hashCode(isWorker)
    h = h * UnitSpec.HashPrime + prerequisites.hashCode()
    h = h * UnitSpec.HashPrime + trainableKinds.hashCode()
    h = h * UnitSpec.HashPrime + weapon.hashCode()
    h = h * UnitSpec.HashPrime + java.lang.Long.hashCode(sightRange.raw)
    h = h * UnitSpec.HashPrime + visionElevationBonus
    h = h * UnitSpec.HashPrime + java.lang.Boolean.hashCode(isResource)
    h = h * UnitSpec.HashPrime + java.lang.Boolean.hashCode(isRefinery)
    var i: Int = 0
    while i < sightMask.length do
      h = h * UnitSpec.HashPrime + sightMask(i)
      i += 1
    h
  end hashCode
end UnitSpec

object UnitSpec:
  private inline val HashPrime = 31
  private inline val ResourceUnitKindId = -1
  private inline val ResourceRadiusNum = 3L
  private inline val ResourceRadiusDen = 5L
  private inline val MaxGroundUnitRadiusNum = 3L
  private inline val MaxGroundUnitRadiusDen = 4L

  /** Largest collision radius supported for moving ground units (enforced when constructing `GameRules`).
    *
    * Notes:
    *   - `MovementPhase.adjustedTileCenter` shifts waypoints by `radius - 1/2 + 1/16`, which leaves the tile for
    *     `radius > 15/16`. `0.75` (the Artillery Tank) is the widest radius exercised through ramps and wall
    *     corners (`MovementSuite`).
    *   - `FlowField` is not clearance-aware: any unit wider than `0.5` relies on map gaps of at least 2 tiles. Make
    *     it clearance-aware before raising this limit.
    *   - Wide "Colossus-class" ground units are anticipated by the architecture (`visionElevationBonus`).
    *     `VisionGridSuite` builds one at radius `1.0` but bypasses `GameRules`, so it is unaffected; shipping such
    *     a unit in a real scenario will (intentionally) trip this check.
    */
  val MaxGroundUnitRadius: Fixed = Fixed.fromRatio(MaxGroundUnitRadiusNum, MaxGroundUnitRadiusDen)

  def apply(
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
    visionElevationBonus: Int = 0,
    isResource: Boolean = false,
    isRefinery: Boolean = false,
  ): UnitSpec =
    new UnitSpec(
      kind = kind,
      name = name,
      maxHp = maxHp,
      moveSpeed = moveSpeed,
      radius = radius,
      supplyCost = supplyCost,
      layer = layer,
      mineralCost = mineralCost,
      gasCost = gasCost,
      buildTicks = buildTicks,
      supplyProvided = supplyProvided,
      footprintTiles = footprintTiles,
      isDropoff = isDropoff,
      isWorker = isWorker,
      prerequisites = prerequisites,
      trainableKinds = trainableKinds,
      weapon = weapon,
      sightRange = sightRange,
      visionElevationBonus = visionElevationBonus,
      isResource = isResource,
      isRefinery = isRefinery,
      sightMask = VisionGrid.rowHalfWidthsFor(sightRange),
    )
  end apply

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
  unitSpecs.valuesIterator.foreach(GameRules.requireSupportedRadius)

  def specOf(kind: UnitKindId): Option[UnitSpec] = unitSpecs.get(kind.value)
end GameRules

object GameRules:
  val Empty: GameRules = GameRules(IntMap.empty, StaticMap.DefaultArena)

  /** Builds `GameRules` and interns `sightMask` across all `UnitSpec`s sharing the same `sightRange`. */
  def fromSpecs(specs: Seq[UnitSpec], map: StaticMap = StaticMap.DefaultArena): GameRules =
    val bySightRaw = scala.collection.mutable.HashMap.empty[Long, IArray[Int]]
    val table: IntMap[UnitSpec] =
      specs.foldLeft(IntMap.empty[UnitSpec]): (acc, spec) =>
        val sharedMask: IArray[Int] = bySightRaw.getOrElseUpdate(spec.sightRange.raw, spec.sightMask)
        val interned: UnitSpec =
          if spec.sightMask.asInstanceOf[AnyRef] eq sharedMask.asInstanceOf[AnyRef] then spec
          else spec.copy(sightMask = sharedMask)
        acc.updated(interned.kind.value, interned)
    GameRules(table, map)
  end fromSpecs

  private def requireSupportedRadius(spec: UnitSpec): Unit =
    val isMovingGround: Boolean = spec.moveSpeed.isPositive && spec.layer == MovementLayer.Ground
    require(
      !isMovingGround || spec.radius <= UnitSpec.MaxGroundUnitRadius,
      s"Moving ground UnitSpec '${spec.name}' has radius ${spec.radius.toDouble}, which exceeds " +
        s"UnitSpec.MaxGroundUnitRadius (${UnitSpec.MaxGroundUnitRadius.toDouble}). Before raising the limit, fix " +
        "MovementPhase.adjustedTileCenter (waypoint shift leaves the tile for radius > 15/16) and make FlowField " +
        "clearance-aware.",
    )
  end requireSupportedRadius
end GameRules
