package bluesky.core.sim

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.*

/** The ground units in one frozen `GameState` that hold their position. Like in SC2, they are solid: other ground units
  * walk around them, whoever they belong to. Only ask about ground units, as aircraft pass over them.
  */
private[sim] final class HoldingUnits(state: GameState, standing: StandingUnits):
  import HoldingUnits.*

  /** Where `unit` gets to with `step` if it slides along the holding units in its way. `move` gives the position
    * after a step without regard to them.
    *
    * A unit that can get past them (`hasWay`) slides at full speed. Any other one only slides as far as `step` leads
    * that way, so it comes to rest instead of jumping to and fro. A unit that is wedged between them stays where it is.
    */
  def stepAround(unit: EntityBase, step: Vec2, hasWay: Boolean)(move: Vec2 => Vec2): Vec2 =
    val direct: Vec2 = move(step)
    val first: EntityBase | Null = obstacleAt(unit, direct)
    if first eq null then direct
    else
      val slide: Vec2 = slideAlong(unit, first, step, hasWay)
      val aside: Vec2 = move(slide)
      val second: EntityBase | Null = obstacleAt(unit, aside)
      if second eq null then aside
      else
        val nextSlide: Vec2 = slideAlong(unit, second, slide, hasWay)
        val past: Vec2 = move(nextSlide)
        if nextSlide.dot(step).isNegative || (obstacleAt(unit, past) ne null) then unit.transform.position
        else past
  end stepAround

  /** Whether a holding unit that the player of `unit` knows of is no more than about one step away from it. */
  def isNextTo(unit: EntityBase): Boolean =
    existsKnown(unit, unit.transform.position, unit.spec.maxStepPerTick + ReachMargin)
  end isNextTo

  /** Whether `unit` would run into a holding unit that its player knows of with `step`. */
  def isInWay(unit: EntityBase, step: Vec2): Boolean =
    val obstacle: EntityBase | Null = obstacleAt(unit, unit.transform.position + step)
    (obstacle ne null) && isKnownTo(unit.owner, obstacle, state)
  end isInWay

  /** Whether a holding unit that the player of `unit` knows of leaves no room for it at `target`. */
  def isTaken(unit: EntityBase, target: Vec2): Boolean = existsKnown(unit, target, Fixed.Zero)

  private def existsKnown(unit: EntityBase, at: Vec2, margin: Fixed): Boolean =
    var found: Boolean = false
    if standing.anyHolding then
      state.spatialGrid.foreachInRadius(at, unit.transform.radius + margin, state.entities): (otherId, other, _) =>
        if !found && (other ne unit) && standing.holding.contains(otherId) && isKnownTo(unit.owner, other, state) then
          found = true
    found
  end existsKnown

  /** The nearest holding unit that `unit` would run into at `to`, or `null` if none. A unit that already overlaps one
    * may still leave.
    */
  private def obstacleAt(unit: EntityBase, to: Vec2): EntityBase | Null =
    var nearest: EntityBase | Null = null
    var nearestDistSq: Fixed = Fixed.MaxValue
    state.spatialGrid.foreachInRadius(to, unit.transform.radius, state.entities): (otherId, other, distSq) =>
      if distSq < nearestDistSq && (other ne unit) && standing.holding.contains(otherId) then
        val minDist: Fixed = unit.transform.radius + other.transform.radius
        val isCloser: Boolean = distSq < unit.transform.position.distanceSquaredTo(other.transform.position)
        if distSq < minDist.squared && isCloser then
          nearest = other
          nearestDistSq = distSq
    nearest
  end obstacleAt

  /** A step at right angles to the direction of `obstacle`, to the side that `step` leans to. It is as long as `step`
    * if `isFull`, otherwise as long as the part of `step` in this direction.
    */
  private def slideAlong(unit: EntityBase, obstacle: EntityBase, step: Vec2, isFull: Boolean): Vec2 =
    val away: Vec2 = (unit.transform.position - obstacle.transform.position).normalized
    val tangent: Vec2 = Vec2(-away.y, away.x)
    val along: Fixed = step.dot(tangent)
    if !isFull then tangent * along
    else if along.isNegative then -tangent * step.length
    else tangent * step.length
  end slideAlong

end HoldingUnits

private[sim] object HoldingUnits:
  private inline val ReachMarginNum = 1L
  private inline val ReachMarginDen = 8L

  private val ReachMargin: Fixed = Fixed.fromRatio(ReachMarginNum, ReachMarginDen)

  /** Whether `player` sees `unit`, or owns it. */
  def isKnownTo(player: PlayerId, unit: EntityBase, state: GameState): Boolean =
    unit.owner == player || state.fogOfWar.get(player.value).forall(_.isPositionVisible(unit.transform.position))
  end isKnownTo
end HoldingUnits
