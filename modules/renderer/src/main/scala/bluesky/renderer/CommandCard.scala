package bluesky.renderer

import bluesky.core.model.*
import javafx.scene.canvas.GraphicsContext
import javafx.scene.input.KeyCode
import javafx.scene.paint.Color
import javafx.scene.text.Font

/** Action triggered by clicking a Command Card button or pressing its hotkey. */
enum CardAction(val tag: Int):
  case EnterBuildMode(buildingKind: UnitKindId) extends CardAction(CardAction.TagEnterBuildMode)
  case TrainUnit(buildingKind: UnitKindId, unitKind: UnitKindId) extends CardAction(CardAction.TagTrainUnit)
  case ArmAttackMove extends CardAction(CardAction.TagArmAttackMove)
  case StopSelected extends CardAction(CardAction.TagStopSelected)
  case CancelBuildMode extends CardAction(CardAction.TagCancelBuildMode)
  case HoldPositionSelected extends CardAction(CardAction.TagHoldPositionSelected)
  case ArmPatrol extends CardAction(CardAction.TagArmPatrol)
end CardAction

object CardAction:
  inline val TagEnterBuildMode = 0
  inline val TagTrainUnit = 1
  inline val TagArmAttackMove = 2
  inline val TagStopSelected = 3
  inline val TagCancelBuildMode = 4
  inline val TagHoldPositionSelected = 5
  inline val TagArmPatrol = 6
end CardAction

/** Single button displayed in the bottom-right RTS Command Card HUD. */
final case class CardButton(
  hotkey: KeyCode,
  hotkeyLabel: String,
  title: String,
  costLabel: String,
  statusNote: Option[String],
  enabled: Boolean,
  action: CardAction,
)

/** Context-sensitive bottom-right RTS Command Card model, hit-testing, placement anchoring, and renderer. */
object CommandCard:
  inline val Columns = 3
  inline val Rows = 2
  inline val ButtonWidth = 116.0
  inline val ButtonHeight = 52.0
  inline val ButtonGap = 6.0
  inline val PanelPadding = 10.0
  inline val HeaderHeight = 22.0
  inline val PanelMargin = 12.0
  private inline val Zero = 0
  private inline val Half = 0.5
  private inline val One = 1.0
  private inline val Two = 2.0
  private inline val TitleFontSize = 12.0
  private inline val SubFontSize = 10.5
  private inline val HeaderFontSize = 12.0
  private inline val ToastFontSize = 13.0
  private inline val ToastHeight = 28.0
  private inline val ToastGap = 8.0

  private val SlotHotkeys: Vector[(KeyCode, String)] = Vector(
    (KeyCode.Q, "Q"),
    (KeyCode.W, "W"),
    (KeyCode.E, "E"),
    (KeyCode.R, "R"),
  )

  private val PanelBgColor: Color = Color.rgb(12, 16, 22, 0.88)
  private val PanelBorderColor: Color = Color.rgb(68, 84, 108, 0.9)
  private val ButtonEnabledBg: Color = Color.rgb(28, 38, 52, 0.95)
  private val ButtonDisabledBg: Color = Color.rgb(22, 25, 30, 0.82)
  private val ButtonEnabledBorder: Color = Color.rgb(92, 148, 210, 0.9)
  private val ButtonDisabledBorder: Color = Color.rgb(68, 72, 82, 0.65)
  private val HotkeyBadgeColor: Color = Color.rgb(255, 210, 80)
  private val TitleColor: Color = Color.rgb(235, 242, 252)
  private val DisabledTextColor: Color = Color.rgb(132, 140, 152)
  private val CostColor: Color = Color.rgb(125, 225, 255)
  private val ErrorNoteColor: Color = Color.rgb(255, 110, 100)
  private val HeaderTextColor: Color = Color.rgb(185, 205, 230)
  private val ToastBgColor: Color = Color.rgb(42, 18, 18, 0.88)
  private val ToastTextColor: Color = Color.rgb(255, 195, 95)

  private val HeaderFont: Font = Font.font("Monospaced", HeaderFontSize)
  private val TitleFont: Font = Font.font("Monospaced", TitleFontSize)
  private val SubFont: Font = Font.font("Monospaced", SubFontSize)
  private val ToastFont: Font = Font.font("Monospaced", ToastFontSize)

  val PanelWidth: Double = PanelPadding * Two + Columns * ButtonWidth + (Columns - 1) * ButtonGap
  val PanelHeight: Double = PanelPadding * Two + HeaderHeight + Rows * ButtonHeight + (Rows - 1) * ButtonGap

  /** Computes the snapped top-left `TileCoord` centering a square `footprintTiles` building under `(wx, wy)`. */
  def placementAnchorFor(worldX: Double, worldY: Double, footprintTiles: Int): TileCoord =
    val offset: Double = footprintTiles.toDouble * Half - Half
    TileCoord(math.floor(worldX - offset).toInt, math.floor(worldY - offset).toInt)
  end placementAnchorFor

  /** Computes context-sensitive Command Card buttons and header label for the current selection. */
  def buttonsFor(
    state: GameState,
    rules: GameRules,
    controlledPlayer: PlayerId,
    selected: Set[EntityId],
    pendingBuildKind: Option[UnitKindId],
  ): (String, Vector[CardButton]) =
    val playerOpt: Option[PlayerState] = state.playerOf(controlledPlayer)

    pendingBuildKind match
      case Some(bKind) =>
        val name: String = rules.specOf(bKind).map(_.name).getOrElse("Building")
        val cancelBtn: CardButton = CardButton(
          hotkey = KeyCode.ESCAPE,
          hotkeyLabel = "ESC",
          title = "Cancel",
          costLabel = "RMB / ESC",
          statusNote = None,
          enabled = true,
          action = CardAction.CancelBuildMode,
        )
        (s"Place $name (LMB)", Vector(cancelBtn))

      case None =>
        val selectedOwned: Vector[(EntityId, EntityBase, UnitSpec)] =
          selected.toVector.sortBy(_.value).flatMap: id =>
            for
              base <- state.entityOf(id)
              if base.owner == controlledPlayer && !base.spec.isResource
            yield (id, base, base.spec)

        if selectedOwned.isEmpty then ("No Selection", Vector.empty)
        else
          val completedProducerOpt: Option[(EntityId, EntityBase, UnitSpec)] =
            selectedOwned.find: (id, _, spec) =>
              spec.isBuilding && spec.trainableKinds.nonEmpty && !state.underConstruction.contains(id.value)

          val workerOpt: Option[(EntityId, EntityBase, UnitSpec)] =
            selectedOwned.find((_, _, spec) => spec.isWorker)

          completedProducerOpt match
            case Some((_, _, bSpec)) =>
              val trainButtons: Vector[CardButton] =
                bSpec.trainableKinds.zip(SlotHotkeys).flatMap:
                  case (uKind, (key, keyLabel)) =>
                    rules.specOf(uKind).map: uSpec =>
                      val (enabled, note) = checkTrainAvailability(state, rules, controlledPlayer, playerOpt, uSpec)
                      CardButton(
                        hotkey = key,
                        hotkeyLabel = keyLabel,
                        title = shortName(uSpec.name),
                        costLabel = formatCost(uSpec.mineralCost, uSpec.gasCost),
                        statusNote = note,
                        enabled = enabled,
                        action = CardAction.TrainUnit(bSpec.kind, uKind),
                      )
              (s"${bSpec.name} (Train)", trainButtons)

            case None =>
              workerOpt match
                case Some(_) =>
                  val buildableSpecs: Vector[UnitSpec] =
                    rules.unitSpecs.valuesIterator
                      .filter(_.isBuilding)
                      .toVector
                      .sortBy(s => (s.mineralCost, s.gasCost, s.kind.value))
                  val buildButtons: Vector[CardButton] =
                    buildableSpecs.zip(SlotHotkeys).map:
                      case (bSpec, (key, keyLabel)) =>
                        val (enabled, note) = checkBuildAvailability(state, rules, controlledPlayer, playerOpt, bSpec)
                        CardButton(
                          hotkey = key,
                          hotkeyLabel = keyLabel,
                          title = shortName(bSpec.name),
                          costLabel = formatCost(bSpec.mineralCost, bSpec.gasCost),
                          statusNote = note,
                          enabled = enabled,
                          action = CardAction.EnterBuildMode(bSpec.kind),
                        )
                  val stopBtn: CardButton = CardButton(
                    hotkey = KeyCode.S,
                    hotkeyLabel = "S",
                    title = "Stop",
                    costLabel = "",
                    statusNote = None,
                    enabled = true,
                    action = CardAction.StopSelected,
                  )
                  ("Worker (Build)", buildButtons :+ stopBtn)

                case None =>
                  val hasMobile: Boolean = selectedOwned.exists((_, _, s) => !s.isBuilding)
                  if hasMobile then
                    val btns: Vector[CardButton] = Vector(
                      CardButton(
                        KeyCode.A,
                        "A",
                        "Attack-Move",
                        "A + LMB",
                        None,
                        enabled = true,
                        CardAction.ArmAttackMove,
                      ),
                      CardButton(KeyCode.P, "P", "Patrol", "P + LMB", None, enabled = true, CardAction.ArmPatrol),
                      CardButton(
                        KeyCode.H,
                        "H",
                        "Hold Pos",
                        "",
                        None,
                        enabled = true,
                        CardAction.HoldPositionSelected,
                      ),
                      CardButton(KeyCode.S, "S", "Stop", "", None, enabled = true, CardAction.StopSelected),
                    )
                    (s"Squad (${selectedOwned.size})", btns)
                  else
                    val bName: String = selectedOwned.head._3.name
                    val constructing: Boolean = state.underConstruction.contains(selectedOwned.head._1.value)
                    (if constructing then s"$bName (Building...)" else bName, Vector.empty)
  end buttonsFor

  /** Returns `true` if `(screenX, screenY)` lies inside the Command Card panel bounds. */
  def containsPoint(screenX: Double, screenY: Double, canvasWidth: Double, canvasHeight: Double): Boolean =
    val px: Double = panelLeft(canvasWidth)
    val py: Double = panelTop(canvasHeight)
    screenX >= px && screenX <= px + PanelWidth && screenY >= py && screenY <= py + PanelHeight
  end containsPoint

  /** Returns the `CardButton` clicked at `(screenX, screenY)`, if any. */
  def hitTest(
    screenX: Double,
    screenY: Double,
    canvasWidth: Double,
    canvasHeight: Double,
    buttons: Vector[CardButton],
  ): Option[CardButton] =
    val px: Double = panelLeft(canvasWidth)
    val py: Double = panelTop(canvasHeight)
    var idx: Int = Zero
    var hit: Option[CardButton] = None
    while idx < buttons.size && idx < Columns * Rows && hit.isEmpty do
      val (bx, by) = buttonOrigin(px, py, idx)
      if screenX >= bx && screenX <= bx + ButtonWidth && screenY >= by && screenY <= by + ButtonHeight then
        hit = Some(buttons(idx))
      idx += 1
    hit
  end hitTest

  /** Draws the Command Card panel (and optional toast message above it) at the bottom-right corner. */
  def draw(
    gc: GraphicsContext,
    canvasWidth: Double,
    canvasHeight: Double,
    header: String,
    buttons: Vector[CardButton],
    toastOpt: Option[String],
  ): Unit =
    val px: Double = panelLeft(canvasWidth)
    val py: Double = panelTop(canvasHeight)

    toastOpt.foreach: msg =>
      val ty: Double = py - ToastGap - ToastHeight
      gc.setFill(ToastBgColor)
      gc.fillRoundRect(px, ty, PanelWidth, ToastHeight, 6.0, 6.0)
      gc.setStroke(ErrorNoteColor)
      gc.setLineWidth(One)
      gc.strokeRoundRect(px, ty, PanelWidth, ToastHeight, 6.0, 6.0)
      gc.setFill(ToastTextColor)
      gc.setFont(ToastFont)
      gc.fillText(msg, px + PanelPadding, ty + 18.0)

    if buttons.nonEmpty || header != "No Selection" then
      gc.setFill(PanelBgColor)
      gc.fillRoundRect(px, py, PanelWidth, PanelHeight, 8.0, 8.0)
      gc.setStroke(PanelBorderColor)
      gc.setLineWidth(1.5)
      gc.strokeRoundRect(px, py, PanelWidth, PanelHeight, 8.0, 8.0)

      gc.setFill(HeaderTextColor)
      gc.setFont(HeaderFont)
      gc.fillText(header, px + PanelPadding, py + PanelPadding + 12.0)

      var idx: Int = Zero
      while idx < buttons.size && idx < Columns * Rows do
        val btn: CardButton = buttons(idx)
        val (bx, by) = buttonOrigin(px, py, idx)
        gc.setFill(if btn.enabled then ButtonEnabledBg else ButtonDisabledBg)
        gc.fillRoundRect(bx, by, ButtonWidth, ButtonHeight, 5.0, 5.0)
        gc.setStroke(if btn.enabled then ButtonEnabledBorder else ButtonDisabledBorder)
        gc.setLineWidth(One)
        gc.strokeRoundRect(bx, by, ButtonWidth, ButtonHeight, 5.0, 5.0)

        gc.setFill(if btn.enabled then HotkeyBadgeColor else DisabledTextColor)
        gc.setFont(SubFont)
        gc.fillText(s"[${btn.hotkeyLabel}]", bx + 6.0, by + 15.0)

        gc.setFill(if btn.enabled then TitleColor else DisabledTextColor)
        gc.setFont(TitleFont)
        gc.fillText(btn.title, bx + 6.0, by + 31.0)

        btn.statusNote match
          case Some(note) =>
            gc.setFill(ErrorNoteColor)
            gc.setFont(SubFont)
            gc.fillText(note, bx + 6.0, by + 45.0)
          case None if btn.costLabel.nonEmpty =>
            gc.setFill(CostColor)
            gc.setFont(SubFont)
            gc.fillText(btn.costLabel, bx + 6.0, by + 45.0)
          case None => ()
        idx += 1
  end draw

  private def panelLeft(canvasWidth: Double): Double =
    math.max(PanelMargin, canvasWidth - PanelWidth - PanelMargin)
  end panelLeft

  private def panelTop(canvasHeight: Double): Double =
    math.max(PanelMargin, canvasHeight - PanelHeight - PanelMargin)
  end panelTop

  private def buttonOrigin(panelX: Double, panelY: Double, slotIndex: Int): (Double, Double) =
    val col: Int = slotIndex % Columns
    val row: Int = slotIndex / Columns
    val bx: Double = panelX + PanelPadding + col * (ButtonWidth + ButtonGap)
    val by: Double = panelY + PanelPadding + HeaderHeight + row * (ButtonHeight + ButtonGap)
    (bx, by)
  end buttonOrigin

  private def checkBuildAvailability(
    state: GameState,
    rules: GameRules,
    playerId: PlayerId,
    playerOpt: Option[PlayerState],
    spec: UnitSpec,
  ): (Boolean, Option[String]) =
    val missingPrereq: Option[UnitKindId] = spec.prerequisites.find(req => !state.hasCompletedBuilding(playerId, req))
    missingPrereq match
      case Some(reqKind) =>
        val reqName: String = rules.specOf(reqKind).map(s => shortName(s.name)).getOrElse("Tech")
        (false, Some(s"Need $reqName"))
      case None =>
        playerOpt match
          case Some(p) if p.minerals < spec.mineralCost => (false, Some("Need Min"))
          case Some(p) if p.gas < spec.gasCost          => (false, Some("Need Gas"))
          case Some(_)                                  => (true, None)
          case None                                     => (false, Some("No Player"))
  end checkBuildAvailability

  private def checkTrainAvailability(
    state: GameState,
    rules: GameRules,
    playerId: PlayerId,
    playerOpt: Option[PlayerState],
    spec: UnitSpec,
  ): (Boolean, Option[String]) =
    val (baseOk, baseNote) = checkBuildAvailability(state, rules, playerId, playerOpt, spec)
    if !baseOk then (false, baseNote)
    else
      playerOpt match
        case Some(p) if !p.hasSupplyFor(spec.supplyCost) => (false, Some("Supply!"))
        case _                                           => (true, None)
  end checkTrainAvailability

  private def formatCost(minerals: Int, gas: Int): String =
    if minerals > Zero && gas > Zero then s"${minerals}M ${gas}G"
    else if minerals > Zero then s"${minerals}M"
    else if gas > Zero then s"${gas}G"
    else "Free"
  end formatCost

  private def shortName(name: String): String =
    if name == "Artillery Tank" then "Tank"
    else if name == "Command Base" then "Cmd Base"
    else if name == "Supply Depot" then "Depot"
    else name
  end shortName

end CommandCard
