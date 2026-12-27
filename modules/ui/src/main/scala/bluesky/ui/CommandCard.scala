package bluesky.ui

import bluesky.core.model.*
import bluesky.core.sim.CommandPhase
import bluesky.core.util.VectorConcat
import scala.annotation.switch

/** Action triggered by clicking a Command Card button or pressing its hotkey. */
enum CardAction(val tag: Int) derives CanEqual:
  case EnterBuildMode(buildingKind: UnitKindId) extends CardAction(CardAction.EnterBuildModeTag)
  case TrainUnit(buildingKind: UnitKindId, unitKind: UnitKindId) extends CardAction(CardAction.TrainUnitTag)
  case ArmAttackMove extends CardAction(CardAction.ArmAttackMoveTag)
  case StopSelected extends CardAction(CardAction.StopSelectedTag)
  case CancelBuildMode extends CardAction(CardAction.CancelBuildModeTag)
  case HoldPositionSelected extends CardAction(CardAction.HoldPositionSelectedTag)
  case ArmPatrol extends CardAction(CardAction.ArmPatrolTag)
  case CancelProduction(buildingId: EntityId, queueIndex: Int) extends CardAction(CardAction.CancelProductionTag)
  case CancelConstruction(buildingId: EntityId) extends CardAction(CardAction.CancelConstructionTag)
  case ReturnCargoSelected extends CardAction(CardAction.ReturnCargoSelectedTag)
  case HaltConstructionSelected extends CardAction(CardAction.HaltConstructionSelectedTag)
end CardAction

object CardAction:
  inline val EnterBuildModeTag = 0
  inline val TrainUnitTag = 1
  inline val ArmAttackMoveTag = 2
  inline val StopSelectedTag = 3
  inline val CancelBuildModeTag = 4
  inline val HoldPositionSelectedTag = 5
  inline val ArmPatrolTag = 6
  inline val CancelProductionTag = 7
  inline val CancelConstructionTag = 8
  inline val ReturnCargoSelectedTag = 9
  inline val HaltConstructionSelectedTag = 10
end CardAction

/** Single button displayed in the bottom-right RTS Command Card HUD. `refusal` is what the announcer says when a
  * disabled one is used.
  */
final case class CardButton(
  hotkey: UiKey,
  hotkeyLabel: String,
  title: String,
  costLabel: String,
  statusNote: Option[String],
  enabled: Boolean,
  action: CardAction,
  refusal: Option[VoiceLine] = None,
)

/** Context-sensitive bottom-right RTS Command Card model, hit-testing, layout, and placement anchoring. */
object CommandCard:
  inline val Columns = 3
  inline val Rows = 3
  inline val ButtonWidth = 116.0
  inline val ButtonHeight = 52.0
  inline val ButtonGap = 6.0
  inline val PanelPadding = 10.0
  inline val HeaderHeight = 22.0
  inline val PanelMargin = 12.0
  private inline val RefinerySnapTiles = 3.0

  private val SlotHotkeys: Vector[(UiKey, String)] = Vector(
    (UiKey.Q, UiKey.Q.label),
    (UiKey.W, UiKey.W.label),
    (UiKey.E, UiKey.E.label),
    (UiKey.R, UiKey.R.label),
    (UiKey.T, UiKey.T.label),
  )

  val PanelWidth: Double = PanelPadding * 2.0 + Columns * ButtonWidth + (Columns - 1) * ButtonGap
  val PanelHeight: Double = PanelPadding * 2.0 + HeaderHeight + Rows * ButtonHeight + (Rows - 1) * ButtonGap

  def panelLeft(canvasWidth: Double): Double =
    math.max(PanelMargin, canvasWidth - PanelWidth - PanelMargin)
  end panelLeft

  def panelTop(canvasHeight: Double): Double =
    math.max(PanelMargin, canvasHeight - PanelHeight - PanelMargin)
  end panelTop

  def buttonOrigin(panelX: Double, panelY: Double, slotIndex: Int): (Double, Double) =
    val col: Int = slotIndex % Columns
    val row: Int = slotIndex / Columns
    val bx: Double = panelX + PanelPadding + col * (ButtonWidth + ButtonGap)
    val by: Double = panelY + PanelPadding + HeaderHeight + row * (ButtonHeight + ButtonGap)
    (bx, by)
  end buttonOrigin

  /** Computes the snapped top-left `TileCoord` centering a square `footprintTiles` building under `(wx, wy)`. */
  def placementAnchorFor(worldX: Double, worldY: Double, footprintTiles: Int): TileCoord =
    val offset: Double = footprintTiles.toDouble * 0.5 - 0.5
    TileCoord(math.floor(worldX - offset).toInt, math.floor(worldY - offset).toInt)
  end placementAnchorFor

  /** The top-left tile where `spec` would be built for a cursor at `(worldX, worldY)`. Refineries snap to the nearest
    * geyser close to the cursor.
    */
  def placementAnchor(state: GameState, spec: UnitSpec, worldX: Double, worldY: Double): TileCoord =
    val (centerX, centerY) =
      if !spec.isRefinery then (worldX, worldY)
      else
        state.resources.iterator
          .collect:
            case (id, node) if node.kind == ResourceKind.Gas => state.entities.get(id).map(_.transform.position)
          .flatten
          .map(pos => (pos.x.toDouble, pos.y.toDouble))
          .filter((x, y) => math.hypot(x - worldX, y - worldY) <= RefinerySnapTiles)
          .minByOption((x, y) => math.hypot(x - worldX, y - worldY))
          .getOrElse((worldX, worldY))
    placementAnchorFor(centerX, centerY, spec.footprintTiles)
  end placementAnchor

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
          hotkey = UiKey.Escape,
          hotkeyLabel = UiKey.Escape.label,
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
          val hasCombatUnits: Boolean = selectedOwned.exists((_, _, spec) => !spec.isBuilding && !spec.isWorker)
          val hasWorkers: Boolean = selectedOwned.exists((_, _, spec) => spec.isWorker)
          val completedProducerOpt: Option[(EntityId, EntityBase, UnitSpec)] =
            selectedOwned.find: (id, _, spec) =>
              spec.isBuilding && spec.trainableKinds.nonEmpty && !state.underConstruction.contains(id.value)

          if hasCombatUnits then
            val btns: Vector[CardButton] = Vector(
              CardButton(
                UiKey.A,
                UiKey.A.label,
                "Attack-Move",
                "A + LMB",
                None,
                enabled = true,
                CardAction.ArmAttackMove,
              ),
              CardButton(
                UiKey.P,
                UiKey.P.label,
                "Patrol",
                "P + LMB",
                None,
                enabled = true,
                CardAction.ArmPatrol,
              ),
              CardButton(
                UiKey.H,
                UiKey.H.label,
                "Hold Pos",
                "",
                None,
                enabled = true,
                CardAction.HoldPositionSelected,
              ),
              CardButton(
                UiKey.S,
                UiKey.S.label,
                "Stop",
                "",
                None,
                enabled = true,
                CardAction.StopSelected,
              ),
            )
            (s"Squad (${selectedOwned.size})", btns)
          else
            completedProducerOpt match
              case Some((producerId, _, bSpec)) =>
                val trainButtons: Vector[CardButton] =
                  bSpec.trainableKinds.zip(SlotHotkeys).flatMap:
                    case (uKind, (key, keyLabel)) =>
                      rules.specOf(uKind).map: uSpec =>
                        val problem: Option[Unavailable] =
                          trainingProblem(state, rules, controlledPlayer, playerOpt, uSpec)
                        CardButton(
                          hotkey = key,
                          hotkeyLabel = keyLabel,
                          title = shortName(uSpec.name),
                          costLabel = formatCost(uSpec.mineralCost, uSpec.gasCost),
                          statusNote = problem.map(_.note),
                          enabled = problem.isEmpty,
                          action = CardAction.TrainUnit(bSpec.kind, uKind),
                          refusal = problem.map(_.refusal),
                        )
                val queuedCount: Int = state.producers.get(producerId.value).fold(0)(_.items.size)
                val cancelButtons: Vector[CardButton] =
                  if queuedCount == 0 then Vector.empty
                  else
                    Vector(
                      CardButton(
                        hotkey = UiKey.Escape,
                        hotkeyLabel = UiKey.Escape.label,
                        title = "Cancel",
                        costLabel = s"Last of $queuedCount",
                        statusNote = None,
                        enabled = true,
                        action = CardAction.CancelProduction(producerId, queuedCount - 1),
                      ),
                    )
                (s"${bSpec.name} (Train)", VectorConcat.concat(trainButtons, cancelButtons))

              case None if hasWorkers && selectedOwned.forall((id, _, _) => state.isConstructing(id)) =>
                val haltBtn: CardButton = CardButton(
                  hotkey = UiKey.T,
                  hotkeyLabel = UiKey.T.label,
                  title = "Halt",
                  costLabel = "",
                  statusNote = None,
                  enabled = true,
                  action = CardAction.HaltConstructionSelected,
                )
                ("Worker (Constructing)", Vector(haltBtn))

              case None if hasWorkers =>
                val buildableSpecs: Vector[UnitSpec] =
                  rules.unitSpecs.valuesIterator
                    .filter(_.isBuilding)
                    .toVector
                    .sortBy(s => (s.mineralCost, s.gasCost, s.kind.value))
                val buildButtons: Vector[CardButton] =
                  buildableSpecs.zip(SlotHotkeys).map:
                    case (bSpec, (key, keyLabel)) =>
                      val problem: Option[Unavailable] =
                        buildingProblem(state, rules, controlledPlayer, playerOpt, bSpec)
                      CardButton(
                        hotkey = key,
                        hotkeyLabel = keyLabel,
                        title = shortName(bSpec.name),
                        costLabel = formatCost(bSpec.mineralCost, bSpec.gasCost),
                        statusNote = problem.map(_.note),
                        enabled = problem.isEmpty,
                        action = CardAction.EnterBuildMode(bSpec.kind),
                        refusal = problem.map(_.refusal),
                      )
                val attackMoveBtn: CardButton = CardButton(
                  hotkey = UiKey.A,
                  hotkeyLabel = UiKey.A.label,
                  title = "Attack-Move",
                  costLabel = "A + LMB",
                  statusNote = None,
                  enabled = true,
                  action = CardAction.ArmAttackMove,
                )
                val stopBtn: CardButton = CardButton(
                  hotkey = UiKey.S,
                  hotkeyLabel = UiKey.S.label,
                  title = "Stop",
                  costLabel = "",
                  statusNote = None,
                  enabled = true,
                  action = CardAction.StopSelected,
                )
                val returnCargoBtn: Option[CardButton] =
                  Option.when(selectedOwned.exists((id, _, _) => state.cargo.contains(id.value))):
                    CardButton(
                      hotkey = UiKey.C,
                      hotkeyLabel = UiKey.C.label,
                      title = "Return Cargo",
                      costLabel = "",
                      statusNote = None,
                      enabled = true,
                      action = CardAction.ReturnCargoSelected,
                    )
                ("Worker (Build)", (buildButtons :+ attackMoveBtn :+ stopBtn) ++ returnCargoBtn)

              case None =>
                selectedOwned.find((id, _, _) => state.underConstruction.contains(id.value)) match
                  case Some((buildingId, _, bSpec)) =>
                    val (refundMinerals, refundGas) = CommandPhase.constructionRefund(bSpec)
                    val cancelBtn: CardButton = CardButton(
                      hotkey = UiKey.Escape,
                      hotkeyLabel = UiKey.Escape.label,
                      title = "Cancel",
                      costLabel = s"+${formatCost(refundMinerals, refundGas)}",
                      statusNote = None,
                      enabled = true,
                      action = CardAction.CancelConstruction(buildingId),
                    )
                    val status: String =
                      if state.isPausedConstruction(controlledPlayer, buildingId) then "Paused" else "Building..."
                    (s"${bSpec.name} ($status)", Vector(cancelBtn))
                  case None =>
                    (selectedOwned.head._3.name, Vector.empty)
  end buttonsFor

  /** The unit order a hotkey gives when the current card has no button for it, e.g. for a mixed selection. */
  def actionWithoutButton(key: UiKey): Option[CardAction] =
    (key.tag: @switch) match
      case UiKey.ATag => Some(CardAction.ArmAttackMove)
      case UiKey.PTag => Some(CardAction.ArmPatrol)
      case UiKey.HTag => Some(CardAction.HoldPositionSelected)
      case UiKey.STag => Some(CardAction.StopSelected)
      case UiKey.CTag => Some(CardAction.ReturnCargoSelected)
      case _          => None
  end actionWithoutButton

  /** The selected workers that `controlledPlayer` owns, in ascending `EntityId` order. */
  def ownedWorkers(state: GameState, controlledPlayer: PlayerId, selected: Set[EntityId]): Vector[EntityId] =
    selected.toVector
      .filter(id => state.entityOf(id).exists(base => base.owner == controlledPlayer && base.spec.isWorker))
      .sortBy(_.value)
  end ownedWorkers

  /** The selected worker that should take on a new building: one without other buildings to put up if possible.
    * Workers that are at work on a building can only take it on as a `queued` order.
    */
  def builderFor(
    state: GameState,
    controlledPlayer: PlayerId,
    selected: Set[EntityId],
    queued: Boolean,
  ): Option[EntityId] =
    def buildingsToDo(id: EntityId): Int =
      state.orders
        .get(id.value)
        .fold(0)(_.orders.count(order => order.tag == UnitOrder.BuildTag || order.tag == UnitOrder.ConstructTag))
    end buildingsToDo
    ownedWorkers(state, controlledPlayer, selected)
      .filter(id => queued || !state.isConstructing(id))
      .minByOption(id => (buildingsToDo(id), id.value))
  end builderFor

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
    var idx: Int = 0
    var hit: Option[CardButton] = None
    while idx < buttons.size && idx < Columns * Rows && hit.isEmpty do
      val (bx, by) = buttonOrigin(px, py, idx)
      if screenX >= bx && screenX <= bx + ButtonWidth && screenY >= by && screenY <= by + ButtonHeight then
        hit = Some(buttons(idx))
      idx += 1
    hit
  end hitTest

  /** Why something cannot be bought right now, for the button and for the announcer. */
  private final case class Unavailable(note: String, refusal: VoiceLine)

  private def buildingProblem(
    state: GameState,
    rules: GameRules,
    playerId: PlayerId,
    playerOpt: Option[PlayerState],
    spec: UnitSpec,
  ): Option[Unavailable] =
    val missingPrereq: Option[UnitKindId] = spec.prerequisites.find(req => !state.hasCompletedBuilding(playerId, req))
    missingPrereq match
      case Some(reqKind) =>
        val reqName: String = rules.specOf(reqKind).map(s => shortName(s.name)).getOrElse("Tech")
        Some(Unavailable(s"Need $reqName", VoiceLine.BuildingRequired))
      case None =>
        playerOpt match
          case Some(p) if p.minerals < spec.mineralCost =>
            Some(Unavailable("Need Min", VoiceLine.NotEnoughMinerals))
          case Some(p) if p.gas < spec.gasCost => Some(Unavailable("Need Gas", VoiceLine.NotEnoughGas))
          case Some(_)                         => None
          case None                            => Some(Unavailable("No Player", VoiceLine.NotEnoughMinerals))
  end buildingProblem

  private def trainingProblem(
    state: GameState,
    rules: GameRules,
    playerId: PlayerId,
    playerOpt: Option[PlayerState],
    spec: UnitSpec,
  ): Option[Unavailable] =
    buildingProblem(state, rules, playerId, playerOpt, spec).orElse:
      Option.when(playerOpt.exists(!_.hasSupplyFor(spec.supplyCost))):
        Unavailable("Supply!", VoiceLine.NotEnoughSupply)
  end trainingProblem

  private def formatCost(minerals: Int, gas: Int): String =
    if minerals > 0 && gas > 0 then s"${minerals}M ${gas}G"
    else if minerals > 0 then s"${minerals}M"
    else if gas > 0 then s"${gas}G"
    else "Free"
  end formatCost

  private def shortName(name: String): String =
    name match
      case "Artillery Tank" => "Tank"
      case "Command Base"   => "Cmd Base"
      case "Supply Depot"   => "Depot"
      case other            => other
  end shortName

end CommandCard
