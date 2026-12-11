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
) derives CanEqual

final case class GameRules(
  unitSpecs: IntMap[UnitSpec],
  map: StaticMap = StaticMap.DefaultArena,
) derives CanEqual:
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
