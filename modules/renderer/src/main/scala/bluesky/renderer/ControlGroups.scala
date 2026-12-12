package bluesky.renderer

import bluesky.core.model.{ EntityBase, EntityId, GameState }
import javafx.scene.canvas.GraphicsContext
import javafx.scene.input.KeyCode
import javafx.scene.paint.Color
import javafx.scene.text.{ Font, FontWeight }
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
      var sumX: Double = ZeroDouble
      var sumY: Double = ZeroDouble
      var count: Int = ZeroInt
      ids.foreach: id =>
        state.entityOf(id).foreach: base =>
          sumX += base.transform.position.x.toDouble
          sumY += base.transform.position.y.toDouble
          count += OneInt
      if count > ZeroInt then Some((sumX / count.toDouble, sumY / count.toDouble))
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
  private inline val ZeroInt = 0
  private inline val OneInt = 1
  private inline val ZeroDouble = 0.0
  private inline val BadgeFontSize = 11.0
  private inline val CountFontSize = 12.0

  val Empty: ControlGroups = ControlGroups(IntMap.empty)

  private val PillBgColor: Color = Color.rgb(14, 20, 28, 0.88)
  private val PillActiveBgColor: Color = Color.rgb(32, 54, 78, 0.94)
  private val PillBorderColor: Color = Color.rgb(78, 102, 134, 0.9)
  private val PillActiveBorderColor: Color = Color.rgb(90, 245, 140, 0.95)
  private val KeyLabelColor: Color = Color.rgb(255, 212, 82)
  private val CountLabelColor: Color = Color.rgb(235, 244, 255)

  private val BadgeFont: Font = Font.font("Monospaced", FontWeight.BOLD, BadgeFontSize)
  private val CountFont: Font = Font.font("Monospaced", FontWeight.BOLD, CountFontSize)
  private given CanEqual[KeyCode, KeyCode] = CanEqual.derived

  def isValidSlot(slot: Int): Boolean = slot >= MinSlot && slot <= MaxSlot

  /** Maps digit keys `DIGIT1..DIGIT9` / `NUMPAD1..NUMPAD9` to control group slot `1..9`. */
  def slotForKey(key: KeyCode): Option[Int] =
    key match
      case KeyCode.DIGIT1 | KeyCode.NUMPAD1 => Some(1)
      case KeyCode.DIGIT2 | KeyCode.NUMPAD2 => Some(2)
      case KeyCode.DIGIT3 | KeyCode.NUMPAD3 => Some(3)
      case KeyCode.DIGIT4 | KeyCode.NUMPAD4 => Some(4)
      case KeyCode.DIGIT5 | KeyCode.NUMPAD5 => Some(5)
      case KeyCode.DIGIT6 | KeyCode.NUMPAD6 => Some(6)
      case KeyCode.DIGIT7 | KeyCode.NUMPAD7 => Some(7)
      case KeyCode.DIGIT8 | KeyCode.NUMPAD8 => Some(8)
      case KeyCode.DIGIT9 | KeyCode.NUMPAD9 => Some(9)
      case _                                => None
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

  /** Draws clickable control-group pills (`[1] 10`, `[2] 4`, ...) immediately to the right of the minimap. */
  def drawBar(
    gc: GraphicsContext,
    canvasHeight: Double,
    minimapRight: Double,
    controlGroups: ControlGroups,
    currentSelection: Set[EntityId],
  ): Unit =
    if !controlGroups.isEmpty then
      val barY: Double = canvasHeight - BarMarginBottom - PillHeight
      var x: Double = minimapRight + BarMarginLeft
      controlGroups.groups.foreach: (slot, ids) =>
        val isActive: Boolean = currentSelection.nonEmpty && currentSelection == ids
        gc.setFill(if isActive then PillActiveBgColor else PillBgColor)
        gc.fillRoundRect(x, barY, PillWidth, PillHeight, 5.0, 5.0)
        gc.setStroke(if isActive then PillActiveBorderColor else PillBorderColor)
        gc.setLineWidth(if isActive then 1.8 else 1.2)
        gc.strokeRoundRect(x, barY, PillWidth, PillHeight, 5.0, 5.0)

        gc.setFill(KeyLabelColor)
        gc.setFont(BadgeFont)
        gc.fillText(s"$slot", x + 5.0, barY + 13.0)

        gc.setFill(CountLabelColor)
        gc.setFont(CountFont)
        gc.fillText(s"${ids.size}", x + 18.0, barY + 25.0)
        x += PillWidth + PillGap
  end drawBar

end ControlGroups
