package bluesky.ui

import bluesky.core.model.{ EntityBase, GameState }

/** Renderer-side cache tracking the direction each unit visually faces. */
final class HeadingCache:
  private inline val MinDirectionSquared = 1e-4

  private val headings = scala.collection.mutable.HashMap.empty[Int, Rotation]

  def size: Int = headings.size

  /** Resolves and caches a unit's visual facing with strict short-circuiting:
    * active combat target -> movement velocity -> cached heading -> player spawn default.
    *
    * A parked unit that others push aside does not turn to where it is pushed.
    */
  def resolve(rawId: Int, base: EntityBase, state: GameState): Rotation =
    val targetBaseOpt: Option[EntityBase] =
      state.combat.get(rawId) match
        case Some(cs) =>
          cs.targetId match
            case Some(tid) => state.entityOf(tid)
            case None      => None
        case None => None

    val heading: Rotation = targetBaseOpt match
      case Some(targetBase) =>
        facing(
          targetBase.transform.position.x.toDouble - base.transform.position.x.toDouble,
          targetBase.transform.position.y.toDouble - base.transform.position.y.toDouble,
          rawId,
          base,
        )
      case None =>
        state.velocities.get(rawId) match
          case Some(vel) if !isParked(rawId, state) => facing(vel.x.toDouble, vel.y.toDouble, rawId, base)
          case _                                    => fallbackHeading(rawId, base)

    headings.update(rawId, heading)
    heading
  end resolve

  /** Drops entries for destroyed entities so the cache stays bounded over long matches. */
  def prune(state: GameState): Unit =
    if headings.nonEmpty then headings.filterInPlace((id, _) => state.entities.contains(id))
  end prune

  /** A harvesting worker has no order at times, but it is on its way somewhere. */
  private def isParked(rawId: Int, state: GameState): Boolean =
    state.orders.get(rawId).forall(_.isEmpty) && !state.harvesters.contains(rawId)
  end isParked

  /** Faces along `(dx, dy)`, or keeps the previous heading when that is too short to give a direction. */
  private def facing(dx: Double, dy: Double, rawId: Int, base: EntityBase): Rotation =
    if dx * dx + dy * dy > MinDirectionSquared then Rotation.along(dx, dy) else fallbackHeading(rawId, base)
  end facing

  private def fallbackHeading(rawId: Int, base: EntityBase): Rotation =
    headings.getOrElse(rawId, if base.owner.value == 2 then Rotation.West else Rotation.East)
  end fallbackHeading

end HeadingCache
