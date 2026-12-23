package bluesky.ui

import bluesky.core.model.{ GameRules, UnitKindId, UnitKinds }
import scala.collection.immutable.IntMap

/** Visual sprite archetype mapped explicitly from `UnitKindId` via a typed catalog (zero string matching). */
enum SpriteKind(val tag: Int) derives CanEqual:
  case Worker extends SpriteKind(SpriteKind.WorkerTag)
  case Marine extends SpriteKind(SpriteKind.MarineTag)
  case Scout extends SpriteKind(SpriteKind.ScoutTag)
  case ArtilleryTank extends SpriteKind(SpriteKind.ArtilleryTankTag)
  case CommandBase extends SpriteKind(SpriteKind.CommandBaseTag)
  case Barracks extends SpriteKind(SpriteKind.BarracksTag)
  case SupplyDepot extends SpriteKind(SpriteKind.SupplyDepotTag)
  case Factory extends SpriteKind(SpriteKind.FactoryTag)
  case Refinery extends SpriteKind(SpriteKind.RefineryTag)
end SpriteKind

object SpriteKind:
  inline val WorkerTag = 0
  inline val MarineTag = 1
  inline val ScoutTag = 2
  inline val ArtilleryTankTag = 3
  inline val CommandBaseTag = 4
  inline val BarracksTag = 5
  inline val SupplyDepotTag = 6
  inline val FactoryTag = 7
  inline val RefineryTag = 8

  /** Explicit `UnitKindId -> SpriteKind` catalog for BlueSky's built-in `UnitKinds`. */
  val DefaultCatalog: IntMap[SpriteKind] = IntMap(
    UnitKinds.Worker.value -> SpriteKind.Worker,
    UnitKinds.Marine.value -> SpriteKind.Marine,
    UnitKinds.Scout.value -> SpriteKind.Scout,
    UnitKinds.ArtilleryTank.value -> SpriteKind.ArtilleryTank,
    UnitKinds.CommandBase.value -> SpriteKind.CommandBase,
    UnitKinds.Barracks.value -> SpriteKind.Barracks,
    UnitKinds.SupplyDepot.value -> SpriteKind.SupplyDepot,
    UnitKinds.Factory.value -> SpriteKind.Factory,
    UnitKinds.Refinery.value -> SpriteKind.Refinery,
  )

  /** Looks up the registered `SpriteKind` for `kind`, throwing immediately if unmapped. */
  def require(catalog: IntMap[SpriteKind], kind: UnitKindId): SpriteKind =
    catalog.getOrElse(
      kind.value,
      throw IllegalStateException(s"No SpriteKind registered for UnitKindId(${kind.value})"),
    )
  end require

  /** Validates that every non-resource `UnitSpec` in `rules` has a registered `SpriteKind` in `catalog`.
    *
    * Fails fast with an `IllegalStateException` listing every unmapped `UnitKindId` rather than falling back.
    */
  def resolveAll(rules: GameRules, catalog: IntMap[SpriteKind]): IntMap[SpriteKind] =
    val missing: Vector[String] =
      rules.unitSpecs.valuesIterator
        .filterNot(_.isResource)
        .filterNot(spec => catalog.contains(spec.kind.value))
        .map(spec => s"UnitKindId(${spec.kind.value}) '${spec.name}'")
        .toVector
    if missing.nonEmpty then
      throw IllegalStateException(s"Missing SpriteKind mapping for: ${missing.mkString(", ")}")
    IntMap.from(
      rules.unitSpecs.valuesIterator
        .filterNot(_.isResource)
        .map(spec => spec.kind.value -> require(catalog, spec.kind)),
    )
  end resolveAll

end SpriteKind
