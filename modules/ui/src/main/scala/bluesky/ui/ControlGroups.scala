package bluesky.ui

import bluesky.core.model.{ EntityBase, EntityId, GameState }
import scala.collection.immutable.IntMap

/** Pure, immutable RTS control groups (`Ctrl+1..9` assign, `Shift+1..9` add, `1..9` recall, double-tap center). */
final case class ControlGroups(groups: IntMap[Set[EntityId]]):
  import ControlGroups.*

  /** Assigns `selection` to group `slot` (`1..9`), clearing the slot if `selection` is empty. */
  def assign(slot: Int, selection: Set[EntityId]): ControlGroups =
    if !isValidSlot(slot) then this
    else if selection.isEmpty then ControlGroups(groups - slot)
    else ControlGroups(groups.updated(slot, selection))
  end assign

  /** Appends `selection` into group `slot` (`1..9`). */
  def add(slot: Int, selection: Set[EntityId]): ControlGroups =
    if !isValidSlot(slot) || selection.isEmpty then this
    else
      val merged: Set[EntityId] = groups.getOrElse(slot, Set.empty) ++ selection
      ControlGroups(groups.updated(slot, merged))
  end add

  /** Recalls living entities in `slot`, returning `None` if the slot is empty. */
  def recall(slot: Int): Option[Set[EntityId]] =
    groups.get(slot).filter(_.nonEmpty)
  end recall

  /** Removes destroyed entities from all control groups, dropping groups that become empty. */
  def prune(aliveEntities: IntMap[EntityBase]): ControlGroups =
    val pruned: IntMap[Set[EntityId]] =
      groups.foldLeft(IntMap.empty[Set[EntityId]]):
        case (acc, (slot, ids)) =>
          val living: Set[EntityId] = ids.filter(id => aliveEntities.contains(id.value))
          if living.isEmpty then acc else acc.updated(slot, living)
    ControlGroups(pruned)
  end prune

  /** Computes the average world position `(wx, wy)` of living entities in `slot` for double-tap camera jump. */
  def centroidOf(slot: Int, state: GameState): Option[(Double, Double)] =
    groups.get(slot).flatMap: ids =>
      var sumX: Double = 0.0
      var sumY: Double = 0.0
      var count: Int = 0
      ids.foreach: id =>
        state.entityOf(id).foreach: base =>
          sumX += base.transform.position.x.toDouble
          sumY += base.transform.position.y.toDouble
          count += 1
      if count > 0 then Some((sumX / count.toDouble, sumY / count.toDouble))
      else None
  end centroidOf

  def isEmpty: Boolean = groups.isEmpty

end ControlGroups

object ControlGroups:
  inline val MinSlot = 1
  inline val MaxSlot = 9
  inline val DoubleTapWindowNanos = 380_000_000L
  inline val PillWidth = 42.0
  inline val PillHeight = 32.0
  inline val PillGap = 5.0
  inline val BarMarginLeft = 10.0
  inline val BarMarginBottom = 12.0

  val Empty: ControlGroups = ControlGroups(IntMap.empty)

  def isValidSlot(slot: Int): Boolean = slot >= MinSlot && slot <= MaxSlot

  /** Maps logical digit keys `Digit1..Digit9` to control group slot `1..9`. */
  def slotForKey(key: UiKey): Option[Int] =
    UiKey.controlGroupSlot(key)
  end slotForKey

  /** Returns the control group slot clicked in the bottom bar next to the minimap, if any. */
  def hitTestBar(
    screenX: Double,
    screenY: Double,
    canvasHeight: Double,
    minimapRight: Double,
    controlGroups: ControlGroups,
  ): Option[Int] =
    val barY: Double = canvasHeight - BarMarginBottom - PillHeight
    if screenY < barY || screenY > barY + PillHeight then None
    else
      var x: Double = minimapRight + BarMarginLeft
      var hit: Option[Int] = None
      controlGroups.groups.keysIterator.foreach: slot =>
        if hit.isEmpty && screenX >= x && screenX <= x + PillWidth then hit = Some(slot)
        x += PillWidth + PillGap
      hit
  end hitTestBar

end ControlGroups
