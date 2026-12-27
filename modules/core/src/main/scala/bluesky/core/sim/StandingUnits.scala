package bluesky.core.sim

import bluesky.core.model.*
import scala.collection.immutable.BitSet
import scala.collection.mutable

/** The units in one frozen `GameState` that are standing where they are meant to be, by entity id. Movement asks for
  * this so often that it is worked out once per tick and shared by all shards.
  *
  * `parked` units have nowhere to go: they have no order, or hold their position. A worker that is harvesting has no
  * order at times, but is not parked. `holding` are the ground units that hold their position.
  */
final case class StandingUnits(parked: BitSet, holding: BitSet) derives CanEqual:
  val anyParked: Boolean = parked.nonEmpty
  val anyHolding: Boolean = holding.nonEmpty
end StandingUnits

object StandingUnits:
  def of(state: GameState): StandingUnits =
    val busy: mutable.BitSet = mutable.BitSet.empty
    val ordered: mutable.BitSet = mutable.BitSet.empty
    state.orders.foreach: (rawId, queue) =>
      if !queue.isEmpty then
        if queue.orders.head.tag == UnitOrder.HoldPositionTag then ordered += rawId else busy += rawId
    state.harvesters.keysIterator.foreach(busy += _)

    val parked: mutable.BitSet = mutable.BitSet.empty
    val holding: mutable.BitSet = mutable.BitSet.empty
    state.entities.foreach: (rawId, base) =>
      if base.spec.moveSpeed.isPositive then
        if !busy.contains(rawId) then parked += rawId
        if ordered.contains(rawId) && base.spec.layer == MovementLayer.Ground then holding += rawId
    StandingUnits(BitSet.fromBitMaskNoCopy(parked.toBitMask), BitSet.fromBitMaskNoCopy(holding.toBitMask))
  end of
end StandingUnits
