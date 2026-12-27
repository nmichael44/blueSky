package bluesky.core.sim

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.*
import scala.collection.mutable

/** The parked units in one frozen `GameState`, grouped into crowds of units that touch each other.
  *
  * Only one unit fits on the point that a whole group is sent to. This tells the others that they are there as well,
  * once they touch the crowd around it. Otherwise they would all keep pushing until each of them has been on the point.
  *
  * Crowds are found on demand and kept in local mutable tables, so an instance must stay within one shard. The answers
  * only depend on `state`, not on the order of the questions.
  *
  * Units that hold their position only count as parked if `includesHolding` is set.
  */
private[sim] final class ParkedCrowds(state: GameState, includesHolding: Boolean):
  import ParkedCrowds.*

  private val crowdOf: mutable.HashMap[Int, Crowd] = mutable.HashMap.empty
  private val coveredGoals: mutable.HashMap[(PlayerId, MovementLayer, Vec2, Fixed), Boolean] = mutable.HashMap.empty

  /** True when a unit of `owner` is parked on `goal`, or no further than `slack` beside it. */
  def isCovered(owner: PlayerId, layer: MovementLayer, goal: Vec2, slack: Fixed): Boolean =
    coveredGoals.getOrElseUpdate(
      (owner, layer, goal, slack), {
        var covered: Boolean = false
        state.spatialGrid.foreachInRadius(goal, slack, state.entities): (rawId, base, _) =>
          if !covered && isParked(rawId, base, owner, layer) then covered = true
        covered
      },
    )
  end isCovered

  /** True when `unit` touches a crowd that has a member at the goal, and is as close to the goal as can be expected
    * with a crowd of that size. A unit that hardly gets any closer to `target` may be further away.
    *
    * `goalDistSq` is the squared distance to the goal, which is not `target` itself if that is in a wall or water.
    */
  def hasJoined(rawId: Int, unit: EntityBase, target: Vec2, goalDistSq: Fixed)(
    isAtGoal: EntityBase => Boolean,
  ): Boolean =
    val spreadSq: Fixed = if isStuck(rawId, unit, target) then StuckSpreadSq else CrowdSpreadSq
    var joined: Boolean = false
    foreachTouching(unit): (otherId, other) =>
      if !joined && otherId != rawId && isParked(otherId, other, unit.owner, unit.spec.layer) then
        val crowd: Crowd = crowdOf.getOrElse(otherId, findCrowd(otherId, other))
        val maxDistSq: Fixed = (crowd.radiusSqSum + unit.transform.radius.squared) * spreadSq
        joined = goalDistSq <= maxDistSq && crowd.members.exists(isAtGoal)
    joined
  end hasJoined

  /** Whether the last step of a unit brought it hardly any closer to `target`. */
  private def isStuck(rawId: Int, unit: EntityBase, target: Vec2): Boolean =
    val lastStep: Vec2 = state.velocities.getOrElse(rawId, Vec2.Zero)
    lastStep.dot((target - unit.transform.position).normalized) < unit.spec.maxStepPerTick * StuckProgress
  end isStuck

  private def findCrowd(startId: Int, start: EntityBase): Crowd =
    val seen: mutable.HashSet[Int] = mutable.HashSet(startId)
    val members: mutable.ArrayBuffer[EntityBase] = mutable.ArrayBuffer(start)
    var radiusSqSum: Fixed = Fixed.Zero
    var next: Int = 0
    while next < members.size do
      val member: EntityBase = members(next)
      radiusSqSum = radiusSqSum + member.transform.radius.squared
      foreachTouching(member): (otherId, other) =>
        if isParked(otherId, other, start.owner, start.spec.layer) && seen.add(otherId) then members += other
      next += 1
    val crowd: Crowd = Crowd(members.toVector, radiusSqSum)
    seen.foreach(crowdOf.update(_, crowd))
    crowd
  end findCrowd

  private def foreachTouching(unit: EntityBase)(visit: (Int, EntityBase) => Unit): Unit =
    val reach: Fixed = unit.transform.radius + TouchMargin
    state.spatialGrid.foreachInRadius(unit.transform.position, reach, state.entities): (otherId, other, _) =>
      visit(otherId, other)
  end foreachTouching

  private def isParked(rawId: Int, base: EntityBase, owner: PlayerId, layer: MovementLayer): Boolean =
    base.owner == owner && base.spec.layer == layer && ParkedCrowds.isParked(rawId, base, state) &&
      (includesHolding || !HoldingUnits.isHolding(rawId, base, state))
  end isParked

end ParkedCrowds

private[sim] object ParkedCrowds:
  private inline val TouchMarginNum = 1L
  private inline val TouchMarginDen = 8L
  // How far a crowd may reach out from the goal, as a multiple of the root of `radiusSqSum`. It is about 1.1 for a
  // round, tightly packed crowd. One that came from one side or stands between walls reaches further, but units only
  // settle for that when they are stuck. Otherwise the last ones would stop at the far end of a long queue.
  private inline val CrowdSpread = 2
  private inline val StuckSpread = 4
  private inline val StuckProgressNum = 1L
  private inline val StuckProgressDen = 2L

  private val TouchMargin: Fixed = Fixed.fromRatio(TouchMarginNum, TouchMarginDen)
  private val CrowdSpreadSq: Fixed = Fixed.fromInt(CrowdSpread * CrowdSpread)
  private val StuckSpreadSq: Fixed = Fixed.fromInt(StuckSpread * StuckSpread)
  private val StuckProgress: Fixed = Fixed.fromRatio(StuckProgressNum, StuckProgressDen)

  /** A unit that has nowhere to go: it has no order, or holds its position. A worker that is harvesting has no order at
    * times, but is not parked.
    */
  def isParked(rawId: Int, base: EntityBase, state: GameState): Boolean =
    // Most units have an order, so this is asked first.
    val hasNowhereToGo: Boolean = state.orders.get(rawId) match
      case Some(queue) => queue.isEmpty || queue.orders.head.tag == UnitOrder.HoldPositionTag
      case None        => true
    hasNowhereToGo && base.spec.moveSpeed.isPositive && !state.harvesters.contains(rawId)
  end isParked

  /** `radiusSqSum` adds up the squared radius of all members, as a measure of the ground they cover. */
  private final case class Crowd(members: Vector[EntityBase], radiusSqSum: Fixed)
end ParkedCrowds
