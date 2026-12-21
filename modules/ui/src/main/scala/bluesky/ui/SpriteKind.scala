package bluesky.ui

import bluesky.core.model.{ MovementLayer, UnitSpec }

/** Visual sprite archetype mapped from `UnitSpec` without polluting `core` with rendering concerns. */
enum SpriteKind(val tag: Int) derives CanEqual:
  case Worker extends SpriteKind(SpriteKind.TagWorker)
  case Marine extends SpriteKind(SpriteKind.TagMarine)
  case Scout extends SpriteKind(SpriteKind.TagScout)
  case ArtilleryTank extends SpriteKind(SpriteKind.TagArtilleryTank)
  case CommandBase extends SpriteKind(SpriteKind.TagCommandBase)
  case Barracks extends SpriteKind(SpriteKind.TagBarracks)
  case SupplyDepot extends SpriteKind(SpriteKind.TagSupplyDepot)
  case Factory extends SpriteKind(SpriteKind.TagFactory)
  case GenericUnit extends SpriteKind(SpriteKind.TagGenericUnit)
  case GenericBuilding extends SpriteKind(SpriteKind.TagGenericBuilding)
end SpriteKind

object SpriteKind:
  inline val TagWorker = 0
  inline val TagMarine = 1
  inline val TagScout = 2
  inline val TagArtilleryTank = 3
  inline val TagCommandBase = 4
  inline val TagBarracks = 5
  inline val TagSupplyDepot = 6
  inline val TagFactory = 7
  inline val TagGenericUnit = 8
  inline val TagGenericBuilding = 9

  private inline val TankKeyword = "tank"
  private inline val ArtilleryKeyword = "artillery"
  private inline val MarineKeyword = "marine"
  private inline val ScoutKeyword = "scout"
  private inline val BarracksKeyword = "barracks"
  private inline val DepotKeyword = "depot"
  private inline val SupplyKeyword = "supply"
  private inline val FactoryKeyword = "factory"

  /** Resolves a `UnitSpec` to its visual sprite archetype. */
  def fromSpec(spec: UnitSpec): SpriteKind =
    val lower: String = spec.name.toLowerCase.nn
    if spec.isBuilding then
      if spec.isDropoff then SpriteKind.CommandBase
      else if lower.contains(FactoryKeyword) then SpriteKind.Factory
      else if lower.contains(BarracksKeyword) then SpriteKind.Barracks
      else if lower.contains(DepotKeyword) || lower.contains(SupplyKeyword) then SpriteKind.SupplyDepot
      else SpriteKind.GenericBuilding
    else if spec.isWorker then SpriteKind.Worker
    else if spec.layer == MovementLayer.Air || lower.contains(ScoutKeyword) then SpriteKind.Scout
    else if lower.contains(TankKeyword) || lower.contains(ArtilleryKeyword) || spec.weapon.exists(_.hasSplash) then
      SpriteKind.ArtilleryTank
    else if lower.contains(MarineKeyword) then SpriteKind.Marine
    else SpriteKind.GenericUnit
  end fromSpec

end SpriteKind
