package bluesky.ui

import bluesky.core.model.{ EntityBase, GameState }

/** Renderer-side cache tracking visual unit facing angles in radians (`0` = east, `Pi` = west). */
final class HeadingCache:
  private inline val VelocityHeadingEps = 1e-4

  private val headings = scala.collection.mutable.HashMap.empty[Int, Double]

  def size: Int = headings.size

  /** Resolves and caches a unit's visual facing angle with strict short-circuiting:
    * active combat target -> movement velocity -> cached heading -> player spawn default.
    */
  def resolve(rawId: Int, base: EntityBase, state: GameState): Double =
    val targetBaseOpt: Option[EntityBase] =
      state.combat.get(rawId) match
        case Some(cs) =>
          cs.targetId match
            case Some(tid) => state.entityOf(tid)
            case None      => None
        case None => None

    val heading: Double = targetBaseOpt match
      case Some(targetBase) =>
        math.atan2(
          targetBase.transform.position.y.toDouble - base.transform.position.y.toDouble,
          targetBase.transform.position.x.toDouble - base.transform.position.x.toDouble,
        )
      case None =>
        state.velocities.get(rawId) match
          case Some(vel) =>
            val vx: Double = vel.x.toDouble
            val vy: Double = vel.y.toDouble
            if vx * vx + vy * vy > VelocityHeadingEps then math.atan2(vy, vx)
            else fallbackHeading(rawId, base)
          case None =>
            fallbackHeading(rawId, base)

    headings.update(rawId, heading)
    heading
  end resolve

  /** Drops entries for destroyed entities so the cache stays bounded over long matches. */
  def prune(state: GameState): Unit =
    if headings.nonEmpty then headings.filterInPlace((id, _) => state.entities.contains(id))
  end prune

  private def fallbackHeading(rawId: Int, base: EntityBase): Double =
    headings.getOrElse(rawId, if base.owner.value == 2 then math.Pi else 0.0)
  end fallbackHeading

end HeadingCache
