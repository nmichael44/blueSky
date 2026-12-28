package bluesky.core.sim

import bluesky.core.model.*
import scala.collection.immutable.BitSet
import scala.collection.mutable

/** The units in one frozen `GameState` that are standing where they are meant to be, by entity id. Movement asks for
  * this so often that it is worked out once per tick and shared by all shards.
  *
  * `parked` units have nowhere to go: they have no order, or hold their position. A worker that is harvesting has no
  * order at times, but is not parked. `holding` are the parked ground units that hold their position.
  */
final case class StandingUnits(parked: BitSet, holding: BitSet) derives CanEqual:
  val anyParked: Boolean = parked.nonEmpty
  val anyHolding: Boolean = holding.nonEmpty
end StandingUnits

object StandingUnits:
  def of(state: GameState): StandingUnits =
    val idCount: Int = if state.entities.isEmpty then 0 else state.entities.lastKey + 1
    val parked: mutable.BitSet = new mutable.BitSet(idCount)
    // `foreachEntry` needs no tuple for each entry, unlike `foreach`.
    state.entities.foreachEntry: (rawId, base) =>
      if base.spec.moveSpeed.isPositive then parked += rawId
    var ordered: List[Int] = Nil
    state.orders.foreachEntry: (rawId, queue) =>
      if !queue.isEmpty then
        if queue.orders.head.tag == UnitOrder.HoldPositionTag then ordered = rawId :: ordered else parked -= rawId
    state.harvesters.foreachEntry((rawId, _) => parked -= rawId)

    val holding: BitSet =
      if ordered.isEmpty then BitSet.empty
      else BitSet.fromSpecific(ordered.iterator.filter(rawId => parked.contains(rawId) && isGround(state, rawId)))
    StandingUnits(BitSet.fromBitMaskNoCopy(parked.toBitMask), holding)
  end of

  private def isGround(state: GameState, rawId: Int): Boolean =
    state.entities.get(rawId).exists(_.spec.layer == MovementLayer.Ground)
  end isGround
end StandingUnits
