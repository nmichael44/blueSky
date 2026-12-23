package bluesky.ui

import bluesky.core.model.*
import scala.annotation.switch
import scala.collection.immutable.IntMap

/** Screen rectangle for the bottom-center selection wireframe & neutral resource inspector panel. */
final case class SelectionPanelRect(
  x: Double,
  y: Double,
  w: Double,
  h: Double,
)

/** Single clickable unit/building wireframe tile inside the multi-unit selection panel. */
final case class WireframeSlot(
  entityId: EntityId,
  spriteKind: SpriteKind,
  badge: String,
  hpRatio: Double,
)

/** Summary details shown when a single friendly unit or building is selected. */
final case class SingleEntityDetail(
  name: String,
  hp: Int,
  maxHp: Int,
  progressLabel: Option[String],
  progressRatio: Double,
)

/** Summary details shown when the player clicks a neutral mineral patch or gas geyser. */
final case class InspectedResource(
  entityId: EntityId,
  kind: ResourceKind,
  remaining: Int,
  maxCapacity: Int,
)

/** Current content displayed inside the bottom-center RTS selection/inspector panel. */
enum SelectionView(val tag: Int):
  case Empty extends SelectionView(SelectionView.EmptyTag)
  case Resource(info: InspectedResource) extends SelectionView(SelectionView.ResourceTag)
  case Entities(
    slots: Vector[WireframeSlot],
    totalCount: Int,
    singleDetail: Option[SingleEntityDetail],
  ) extends SelectionView(SelectionView.EntitiesTag)
end SelectionView

object SelectionView:
  inline val EmptyTag = 0
  inline val ResourceTag = 1
  inline val EntitiesTag = 2
end SelectionView

/** Pure layout, state builder, and click hit-testing for the bottom-center RTS selection & resource inspector. */
object SelectionPanel:
  inline val MaxColumns = 8
  inline val MaxRows = 2
  inline val MaxVisibleSlots = MaxColumns * MaxRows
  inline val SlotWidth = 44.0
  inline val SlotHeight = 38.0
  inline val SlotGap = 5.0
  inline val PanelPadding = 10.0
  inline val PanelMarginBottom = 12.0
  inline val SideClearance = 16.0
  inline val HeaderHeight = 20.0
  private inline val DefaultMineralCap = 1500
  private inline val DefaultGasCap = 2000

  val IdealWidth: Double = PanelPadding * 2.0 + MaxColumns * SlotWidth + (MaxColumns - 1) * SlotGap
  val PanelHeight: Double = PanelPadding * 2.0 + HeaderHeight + MaxRows * SlotHeight + (MaxRows - 1) * SlotGap

  /** Computes the bottom-center panel rectangle between minimap/control groups and the Command Card. */
  def layoutFor(
    canvasWidth: Double,
    canvasHeight: Double,
    leftReservedRightX: Double,
    commandCardLeftX: Double,
  ): Option[SelectionPanelRect] =
    val minX: Double = leftReservedRightX + SideClearance
    val maxX: Double = commandCardLeftX - SideClearance
    val availableW: Double = maxX - minX
    if availableW < SlotWidth * 3.0 + PanelPadding * 2.0 then None
    else
      val panelW: Double = math.min(IdealWidth, availableW)
      val panelX: Double = minX + (availableW - panelW) * 0.5
      val panelY: Double = math.max(PanelMarginBottom, canvasHeight - PanelHeight - PanelMarginBottom)
      Some(SelectionPanelRect(panelX, panelY, panelW, PanelHeight))
  end layoutFor

  def containsPoint(screenX: Double, screenY: Double, rect: SelectionPanelRect): Boolean =
    screenX >= rect.x && screenX <= rect.x + rect.w &&
      screenY >= rect.y && screenY <= rect.y + rect.h
  end containsPoint

  def columnsFor(rect: SelectionPanelRect): Int =
    val innerW: Double = math.max(0.0, rect.w - PanelPadding * 2.0)
    val cols: Int = ((innerW + SlotGap) / (SlotWidth + SlotGap)).toInt
    Math.clamp(cols, 1, MaxColumns)
  end columnsFor

  def slotOrigin(rect: SelectionPanelRect, slotIndex: Int): (Double, Double) =
    val cols: Int = columnsFor(rect)
    val col: Int = slotIndex % cols
    val row: Int = slotIndex / cols
    val sx: Double = rect.x + PanelPadding + col * (SlotWidth + SlotGap)
    val sy: Double = rect.y + PanelPadding + HeaderHeight + row * (SlotHeight + SlotGap)
    (sx, sy)
  end slotOrigin

  /** Returns the `EntityId` of the wireframe tile clicked at `(screenX, screenY)`, if any. */
  def hitTestSlot(
    screenX: Double,
    screenY: Double,
    rect: SelectionPanelRect,
    slots: Vector[WireframeSlot],
  ): Option[EntityId] =
    val maxShown: Int = math.min(slots.size, columnsFor(rect) * MaxRows)
    var i: Int = 0
    var hit: Option[EntityId] = None
    while i < maxShown && hit.isEmpty do
      val (sx, sy) = slotOrigin(rect, i)
      if screenX >= sx && screenX <= sx + SlotWidth && screenY >= sy && screenY <= sy + SlotHeight then
        hit = Some(slots(i).entityId)
      i += 1
    hit
  end hitTestSlot

  /** Builds the display model for the current selection or clicked neutral resource patch. */
  def viewFor(
    state: GameState,
    rules: GameRules,
    spriteKinds: IntMap[SpriteKind],
    controlledPlayer: PlayerId,
    selected: Set[EntityId],
    inspectedResourceId: Option[EntityId],
  ): SelectionView =
    val owned: Vector[(EntityId, EntityBase)] =
      selected.toVector
        .sortBy(_.value)
        .flatMap: id =>
          state.entityOf(id).filter(b => b.owner == controlledPlayer && !b.spec.isResource).map(id -> _)

    if owned.nonEmpty then
      val slots: Vector[WireframeSlot] = owned.take(MaxVisibleSlots).map: (id, base) =>
        val sk: SpriteKind = SpriteKind.require(spriteKinds, base.kind)
        val hpRatio: Double = state.vitals.get(id.value) match
          case Some(v) if v.maxHp.isPositive => Math.clamp(v.hp.raw.toDouble / v.maxHp.raw.toDouble, 0.0, 1.0)
          case _                             => 1.0
        WireframeSlot(id, sk, badgeFor(sk), hpRatio)

      val singleDetail: Option[SingleEntityDetail] =
        if owned.size == 1 then
          val (id, base) = owned.head
          val (hpInt, maxHpInt) = state.vitals.get(id.value) match
            case Some(v) => (v.hp.ceilInt, v.maxHp.ceilInt)
            case None    => (base.spec.maxHp.ceilInt, base.spec.maxHp.ceilInt)
          val (progLabel, progRatio) = state.underConstruction.get(id.value) match
            case Some(c) =>
              val pct: Double =
                if c.totalTicks > 0 then 1.0 - (c.ticksRemaining.toDouble / c.totalTicks.toDouble) else 1.0
              val label: String =
                if state.isPausedConstruction(controlledPlayer, id) then "Paused: needs a worker" else "Building..."
              (Some(label), Math.clamp(pct, 0.0, 1.0))
            case None =>
              state.producers.get(id.value).flatMap(_.items.headOption) match
                case Some(item) =>
                  val unitName: String = rules.specOf(item.unitKind).map(_.name).getOrElse("Unit")
                  val pct: Double =
                    if item.totalTicks > 0 then 1.0 - (item.ticksRemaining.toDouble / item.totalTicks.toDouble) else 1.0
                  (Some(s"Training $unitName"), Math.clamp(pct, 0.0, 1.0))
                case None if base.spec.isRefinery => remainingGas(state, id)
                case None                         => (None, 0.0)
          Some(SingleEntityDetail(base.spec.name, hpInt, maxHpInt, progLabel, progRatio))
        else None

      SelectionView.Entities(slots, owned.size, singleDetail)
    else
      inspectedResourceId.flatMap(id => state.resources.get(id.value).map(id -> _)) match
        case Some((resId, node)) =>
          val cap: Int =
            if node.kind.tag == ResourceKind.MineralsTag then math.max(DefaultMineralCap, node.remaining)
            else math.max(DefaultGasCap, node.remaining)
          SelectionView.Resource(InspectedResource(resId, node.kind, node.remaining, cap))
        case None =>
          SelectionView.Empty
  end viewFor

  /** Label and fill ratio for the gas left under a refinery. A geyser that has run out no longer exists. */
  private def remainingGas(state: GameState, refineryId: EntityId): (Option[String], Double) =
    state.resources.valuesIterator.find(_.refineryId.contains(refineryId)) match
      case Some(node) =>
        (Some(s"Gas: ${node.remaining}"), node.remaining.toDouble / math.max(DefaultGasCap, node.remaining))
      case None => (Some("Geyser exhausted"), 0.0)
  end remainingGas

  /** Filters `selected` to only entities sharing the same `UnitKindId` as `clickedId` (Ctrl+click wireframe). */
  def filterSameKind(clickedId: EntityId, state: GameState, selected: Set[EntityId]): Set[EntityId] =
    state.entityOf(clickedId) match
      case Some(targetBase) =>
        val targetKind: UnitKindId = targetBase.kind
        selected.filter(id => state.entityOf(id).exists(_.kind == targetKind))
      case None =>
        selected
  end filterSameKind

  def badgeFor(kind: SpriteKind): String =
    (kind.tag: @switch) match
      case SpriteKind.WorkerTag        => "WRK"
      case SpriteKind.MarineTag        => "MRN"
      case SpriteKind.ScoutTag         => "SCT"
      case SpriteKind.ArtilleryTankTag => "TNK"
      case SpriteKind.CommandBaseTag   => "CMD"
      case SpriteKind.BarracksTag      => "BRX"
      case SpriteKind.SupplyDepotTag   => "DEP"
      case SpriteKind.FactoryTag       => "FAC"
      case SpriteKind.RefineryTag      => "REF"
      case other                       => throw IllegalStateException(s"Unhandled SpriteKind tag: $other")
  end badgeFor

end SelectionPanel
