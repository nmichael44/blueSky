package bluesky.renderergl

import bluesky.core.model.{ EntityId, GameState, PlayerId, ResourceKind }
import bluesky.engine.NetworkStatus
import bluesky.ui.*
import java.nio.ByteBuffer
import java.nio.file.{ Files, Path }
import org.lwjgl.nanovg.{ NVGColor, NanoVGGL3 }
import org.lwjgl.nanovg.NanoVG.*
import org.lwjgl.system.MemoryUtil
import scala.annotation.switch

/** Immutable snapshot of HUD inputs rendered each frame by `GlHudRenderer`. */
final case class HudFrameData(
  viewportWidth: Float,
  viewportHeight: Float,
  pixelRatio: Float,
  state: GameState,
  controlledPlayer: PlayerId,
  selected: Set[EntityId],
  controlGroups: ControlGroups,
  minimapRect: MinimapRect,
  selectionRectOpt: Option[SelectionPanelRect],
  selectionView: SelectionView,
  cardHeader: String,
  cardButtons: Vector[CardButton],
  toastOpt: Option[String],
  modeTag: String,
  fogEnabled: Boolean,
  vsyncEnabled: Boolean,
  cursorConfined: Boolean,
  fps: Int,
  networkStatus: Option[NetworkStatus],
  showWaitOverlay: Boolean,
  saturationBadges: Vector[SaturationBadge],
)

/** Hardware-accelerated NanoVG vector HUD renderer for BlueSky's LWJGL 3 client.
  *
  * Renders the top resource/status bar, minimap border, control-group pills, center-bottom multi-unit wireframe &
  * neutral resource inspector, bottom-right Command Card + toasts, network status overlays, and Victory/Defeat banners.
  */
final class GlHudRenderer private (
  vg: Long,
  fontBuffer: ByteBuffer,
  colorBuf: NVGColor,
):
  import GlHudRenderer.*

  def render(data: HudFrameData): Unit =
    nvgBeginFrame(vg, data.viewportWidth, data.viewportHeight, data.pixelRatio)
    nvgFontFace(vg, FontName)

    drawSaturationBadges(data)
    drawTopBar(data)
    drawMinimapFrameBorder(data.minimapRect)
    drawControlGroupsBar(data)
    data.selectionRectOpt.foreach(drawSelectionPanel(_, data.selectionView))
    drawCommandCard(data)
    data.networkStatus.foreach(drawNetworkOverlay(data.viewportWidth, data.viewportHeight, _, data.showWaitOverlay))
    MatchBanner
      .forOutcome(data.state.outcome, data.controlledPlayer)
      .foreach(drawMatchBanner(data.viewportWidth, data.viewportHeight, _))

    nvgEndFrame(vg)
  end render

  def dispose(): Unit =
    colorBuf.free()
    NanoVGGL3.nvgDelete(vg)
    MemoryUtil.memFree(fontBuffer)
  end dispose

  private def setFill(r: Float, g: Float, b: Float, a: Float): Unit =
    nvgRGBAf(r, g, b, a, colorBuf)
    nvgFillColor(vg, colorBuf)
  end setFill

  private def setStroke(r: Float, g: Float, b: Float, a: Float, width: Float): Unit =
    nvgRGBAf(r, g, b, a, colorBuf)
    nvgStrokeColor(vg, colorBuf)
    nvgStrokeWidth(vg, width)
  end setStroke

  private def fillRoundRect(x: Float, y: Float, w: Float, h: Float, radius: Float): Unit =
    nvgBeginPath(vg)
    nvgRoundedRect(vg, x, y, w, h, radius)
    nvgFill(vg)
  end fillRoundRect

  private def strokeRoundRect(x: Float, y: Float, w: Float, h: Float, radius: Float): Unit =
    nvgBeginPath(vg)
    nvgRoundedRect(vg, x, y, w, h, radius)
    nvgStroke(vg)
  end strokeRoundRect

  private def drawSaturationBadges(data: HudFrameData): Unit =
    if data.saturationBadges.nonEmpty then
      val topY: Float = HudBarHeight.toFloat
      val vw: Float = data.viewportWidth
      val vh: Float = data.viewportHeight
      val badgeOffset: Float = saturationBadgeOffsetPx(vh.toDouble)
      nvgSave(vg)
      nvgScissor(vg, 0f, topY, vw, math.max(0f, vh - topY))
      nvgFontSize(vg, BadgeFontSizePx)
      nvgTextAlign(vg, NVG_ALIGN_CENTER | NVG_ALIGN_MIDDLE)

      data.saturationBadges.foreach: badge =>
        val cx: Float = badge.screenX.toFloat
        val cy: Float = badge.screenY.toFloat - badgeOffset
        if cx >= -BadgeCullMarginPx && cx <= vw + BadgeCullMarginPx &&
          cy >= topY - BadgeCullMarginPx && cy <= vh + BadgeCullMarginPx
        then
          val label: String = badge.label
          val pw: Float = math.max(BadgeMinWidthPx, label.length.toFloat * BadgeCharWidthPx + BadgePadXPx * 2f)
          val ph: Float = BadgeHeightPx
          val x: Float = cx - pw * 0.5f
          val y: Float = cy - ph * 0.5f

          if !data.minimapRect.overlapsPanel(x.toDouble, y.toDouble, pw.toDouble, ph.toDouble) then
            setFill(0.045f, 0.065f, 0.09f, 0.86f)
            fillRoundRect(x, y, pw, ph, BadgeCornerRadiusPx)

            val (br, bg, bb, tr, tg, tb) = (badge.level.tag: @switch) match
              case SaturationLevel.UnderTag   => (0.38f, 0.48f, 0.62f, 0.95f, 0.97f, 1.0f)
              case SaturationLevel.OptimalTag => (0.31f, 0.92f, 0.50f, 0.38f, 0.98f, 0.56f)
              case SaturationLevel.OverTag    => (1.0f, 0.38f, 0.34f, 1.0f, 0.44f, 0.38f)
              case other => throw IllegalStateException(s"Unhandled SaturationLevel tag: $other")

            setStroke(br, bg, bb, 0.92f, 1.2f)
            strokeRoundRect(x, y, pw, ph, BadgeCornerRadiusPx)
            setFill(tr, tg, tb, 1.0f)
            nvgText(vg, cx, cy + 0.5f, label)

      nvgRestore(vg)
  end drawSaturationBadges

  private def drawTopBar(data: HudFrameData): Unit =
    val w: Float = data.viewportWidth
    val h: Float = HudBarHeight.toFloat

    nvgBeginPath(vg)
    nvgRect(vg, 0f, 0f, w, h)
    setFill(0.04f, 0.055f, 0.08f, 0.94f)
    nvgFill(vg)

    nvgBeginPath(vg)
    nvgMoveTo(vg, 0f, h)
    nvgLineTo(vg, w, h)
    setStroke(0.28f, 0.36f, 0.47f, 0.92f, 1.5f)
    nvgStroke(vg)

    nvgFontSize(vg, 15.5f)
    nvgTextAlign(vg, NVG_ALIGN_LEFT | NVG_ALIGN_MIDDLE)
    val midY: Float = h * 0.52f
    var cx: Float = 14f

    def drawSegment(text: String, r: Float, g: Float, b: Float): Unit =
      setFill(r, g, b, 1.0f)
      val nextX: Float = nvgText(vg, cx, midY, text)
      cx = nextX + 20f
    end drawSegment

    data.controlledPlayer.value match
      case 1 => drawSegment("P1", 0.25f, 0.77f, 1.0f)
      case 2 => drawSegment("P2", 1.0f, 0.36f, 0.36f)
      case n => drawSegment(s"P$n", 0.85f, 0.85f, 0.55f)

    data.state.playerOf(data.controlledPlayer).foreach: p =>
      drawSegment(s"MIN: ${p.minerals}", 0.45f, 0.95f, 1.0f)
      drawSegment(s"GAS: ${p.gas}", 0.47f, 1.0f, 0.66f)
      if p.supplyUsed >= p.supplyCap then drawSegment(s"SUP: ${p.supplyUsed}/${p.supplyCap}", 1.0f, 0.45f, 0.41f)
      else drawSegment(s"SUP: ${p.supplyUsed}/${p.supplyCap}", 1.0f, 1.0f, 1.0f)

    val fogStr: String = if data.fogEnabled then "ON" else "OFF"
    val lockStr: String = if data.cursorConfined then " [LOCK]" else ""
    val statusLine: String =
      s"Tick: ${data.state.tick.value}  FPS: ${data.fps}  " +
        s"Sel: ${data.selected.size}${data.modeTag}  Fog:$fogStr$lockStr"
    drawSegment(statusLine, 0.95f, 0.97f, 1.0f)

    data.networkStatus.foreach: st =>
      val effective: NetworkStatus =
        if st.tag == NetworkStatus.WaitingForTurnTag && !data.showWaitOverlay then NetworkStatus.Running
        else st
      val (nr, ng, nb) = (effective.tag: @switch) match
        case NetworkStatus.RunningTag        => (0.31f, 1.0f, 0.47f)
        case NetworkStatus.WaitingForTurnTag => (1.0f, 0.78f, 0.27f)
        case NetworkStatus.DesyncedTag | NetworkStatus.DisconnectedTag => (1.0f, 0.36f, 0.36f)
        case _                               => (0.76f, 0.82f, 0.91f)
      drawSegment(WorldPicking.formatNetBadge(effective), nr, ng, nb)

    val hints: String = "A+LMB:Attack  RMB:Act  F:Fog  V:VSync  L:Lock  M:Mute  F11:Full"
    nvgFontSize(vg, 12.5f)
    nvgTextAlign(vg, NVG_ALIGN_RIGHT | NVG_ALIGN_MIDDLE)
    if w - 14f > cx + 220f then
      setFill(0.75f, 0.82f, 0.91f, 0.92f)
      nvgText(vg, w - 14f, midY, hints)
  end drawTopBar

  private def drawMinimapFrameBorder(rect: MinimapRect): Unit =
    setStroke(0.32f, 0.42f, 0.56f, 0.95f, 1.8f)
    strokeRoundRect(rect.panelX.toFloat, rect.panelY.toFloat, rect.panelW.toFloat, rect.panelH.toFloat, 6f)
  end drawMinimapFrameBorder

  private def drawControlGroupsBar(data: HudFrameData): Unit =
    if !data.controlGroups.isEmpty then
      val barY: Float = (data.viewportHeight - ControlGroups.BarMarginBottom - ControlGroups.PillHeight).toFloat
      var x: Float = (data.minimapRect.panelRight + ControlGroups.BarMarginLeft).toFloat
      val pw: Float = ControlGroups.PillWidth.toFloat
      val ph: Float = ControlGroups.PillHeight.toFloat
      val step: Float = (ControlGroups.PillWidth + ControlGroups.PillGap).toFloat

      data.controlGroups.groups.foreach: (slot, ids) =>
        val active: Boolean = data.selected.nonEmpty && data.selected == ids
        if active then setFill(0.13f, 0.22f, 0.32f, 0.94f)
        else setFill(0.055f, 0.08f, 0.11f, 0.90f)
        fillRoundRect(x, barY, pw, ph, 5f)

        if active then setStroke(0.35f, 0.96f, 0.55f, 0.96f, 1.8f)
        else setStroke(0.31f, 0.40f, 0.53f, 0.90f, 1.2f)
        strokeRoundRect(x, barY, pw, ph, 5f)

        nvgFontSize(vg, 11.5f)
        nvgTextAlign(vg, NVG_ALIGN_LEFT | NVG_ALIGN_TOP)
        setFill(1.0f, 0.83f, 0.32f, 1.0f)
        nvgText(vg, x + 5f, barY + 4f, s"$slot")

        nvgFontSize(vg, 12.5f)
        nvgTextAlign(vg, NVG_ALIGN_RIGHT | NVG_ALIGN_BOTTOM)
        setFill(0.92f, 0.96f, 1.0f, 1.0f)
        nvgText(vg, x + pw - 5f, barY + ph - 4f, s"${ids.size}")
        x += step
  end drawControlGroupsBar

  private def drawSelectionPanel(rect: SelectionPanelRect, view: SelectionView): Unit =
    (view.tag: @switch) match
      case SelectionView.EmptyTag => ()

      case SelectionView.ResourceTag =>
        val res: InspectedResource = view.asInstanceOf[SelectionView.Resource].info
        val rx: Float = rect.x.toFloat
        val ry: Float = rect.y.toFloat
        val rw: Float = rect.w.toFloat
        val rh: Float = rect.h.toFloat
        drawPanelChrome(rx, ry, rw, rh)

        val isMinerals: Boolean = res.kind.tag == ResourceKind.MineralsTag
        val title: String = if isMinerals then "Mineral Patch (Neutral)" else "Vespene Gas Geyser (Neutral)"
        val (ar, ag, ab) = if isMinerals then (0.35f, 0.92f, 1.0f) else (0.37f, 0.96f, 0.57f)

        nvgFontSize(vg, 14f)
        nvgTextAlign(vg, NVG_ALIGN_LEFT | NVG_ALIGN_TOP)
        setFill(ar, ag, ab, 1.0f)
        nvgText(vg, rx + 14f, ry + 12f, title)

        val ratio: Float = if res.maxCapacity > 0 then res.remaining.toFloat / res.maxCapacity.toFloat else 0f
        nvgFontSize(vg, 13f)
        setFill(0.90f, 0.95f, 1.0f, 1.0f)
        val unitLabel: String = if isMinerals then "Minerals" else "Gas"
        nvgText(vg, rx + 14f, ry + 36f, s"Remaining: ${res.remaining} / ${res.maxCapacity} $unitLabel")

        val barX: Float = rx + 14f
        val barY: Float = ry + 62f
        val barW: Float = math.max(40f, rw - 28f)
        val barH: Float = 14f
        setFill(0.10f, 0.13f, 0.17f, 0.95f)
        fillRoundRect(barX, barY, barW, barH, 4f)
        if ratio > 0f then
          setFill(ar, ag, ab, 0.92f)
          fillRoundRect(barX, barY, barW * Math.clamp(ratio, 0f, 1f), barH, 4f)
        setStroke(0.32f, 0.42f, 0.54f, 0.9f, 1f)
        strokeRoundRect(barX, barY, barW, barH, 4f)

      case SelectionView.EntitiesTag =>
        val ent: SelectionView.Entities = view.asInstanceOf[SelectionView.Entities]
        val rx: Float = rect.x.toFloat
        val ry: Float = rect.y.toFloat
        val rw: Float = rect.w.toFloat
        val rh: Float = rect.h.toFloat
        drawPanelChrome(rx, ry, rw, rh)

        nvgFontSize(vg, 12.5f)
        nvgTextAlign(vg, NVG_ALIGN_LEFT | NVG_ALIGN_TOP)
        setFill(0.73f, 0.81f, 0.91f, 1.0f)
        ent.singleDetail match
          case Some(detail) =>
            nvgText(vg, rx + 10f, ry + 9f, s"${detail.name}   HP: ${detail.hp} / ${detail.maxHp}")
            drawWireframeTile(rect, 0, ent.slots(0))
            detail.progressLabel.foreach: label =>
              val bx: Float = rx + 66f
              val by: Float = ry + 36f
              val bw: Float = math.max(60f, rw - 78f)
              nvgFontSize(vg, 12f)
              setFill(0.95f, 0.97f, 1.0f, 1.0f)
              nvgText(vg, bx, by, label)
              setFill(0.10f, 0.13f, 0.18f, 0.95f)
              fillRoundRect(bx, by + 20f, bw, 11f, 3f)
              setFill(0.32f, 0.82f, 1.0f, 0.95f)
              fillRoundRect(bx, by + 20f, bw * detail.progressRatio.toFloat, 11f, 3f)
          case None =>
            val maxShown: Int = math.min(ent.slots.size, SelectionPanel.columnsFor(rect) * SelectionPanel.MaxRows)
            val overflow: String =
              if ent.totalCount > maxShown then s" (+${ent.totalCount - maxShown} more)" else ""
            nvgText(vg, rx + 10f, ry + 9f, s"Selection (${ent.totalCount})$overflow  [LMB:Focus  Ctrl:Type]")
            var i: Int = 0
            while i < maxShown do
              drawWireframeTile(rect, i, ent.slots(i))
              i += 1

      case other =>
        throw IllegalStateException(s"Unhandled SelectionView tag: $other")
  end drawSelectionPanel

  private def drawWireframeTile(rect: SelectionPanelRect, slotIndex: Int, slot: WireframeSlot): Unit =
    val (sxD, syD) = SelectionPanel.slotOrigin(rect, slotIndex)
    val sx: Float = sxD.toFloat
    val sy: Float = syD.toFloat
    val sw: Float = SelectionPanel.SlotWidth.toFloat
    val sh: Float = SelectionPanel.SlotHeight.toFloat

    val hp: Float = slot.hpRatio.toFloat
    val (hr, hg, hb) =
      if hp > 0.55f then (0.30f, 0.90f, 0.44f)
      else if hp > 0.25f then (0.98f, 0.78f, 0.25f)
      else (1.0f, 0.34f, 0.32f)

    setFill(0.09f, 0.13f, 0.18f, 0.94f)
    fillRoundRect(sx, sy, sw, sh, 4f)
    setStroke(hr, hg, hb, 0.88f, 1.3f)
    strokeRoundRect(sx, sy, sw, sh, 4f)

    nvgFontSize(vg, 12f)
    nvgTextAlign(vg, NVG_ALIGN_CENTER | NVG_ALIGN_MIDDLE)
    setFill(hr, hg, hb, 1.0f)
    nvgText(vg, sx + sw * 0.5f, sy + sh * 0.40f, slot.badge)

    val barW: Float = sw - 8f
    setFill(0.14f, 0.16f, 0.20f, 0.95f)
    fillRoundRect(sx + 4f, sy + sh - 8f, barW, 4f, 1.5f)
    if hp > 0f then
      setFill(hr, hg, hb, 0.96f)
      fillRoundRect(sx + 4f, sy + sh - 8f, barW * hp, 4f, 1.5f)
  end drawWireframeTile

  private def drawCommandCard(data: HudFrameData): Unit =
    val px: Float = CommandCard.panelLeft(data.viewportWidth.toDouble).toFloat
    val py: Float = CommandCard.panelTop(data.viewportHeight.toDouble).toFloat
    val pw: Float = CommandCard.PanelWidth.toFloat
    val ph: Float = CommandCard.PanelHeight.toFloat

    data.toastOpt.foreach: msg =>
      val ty: Float = py - ToastGap - ToastHeight
      setFill(0.18f, 0.08f, 0.08f, 0.92f)
      fillRoundRect(px, ty, pw, ToastHeight, 6f)
      setStroke(1.0f, 0.43f, 0.39f, 0.92f, 1.2f)
      strokeRoundRect(px, ty, pw, ToastHeight, 6f)
      nvgFontSize(vg, 13f)
      nvgTextAlign(vg, NVG_ALIGN_LEFT | NVG_ALIGN_MIDDLE)
      setFill(1.0f, 0.78f, 0.37f, 1.0f)
      nvgText(vg, px + 10f, ty + ToastHeight * 0.52f, msg)

    if data.cardButtons.nonEmpty || data.cardHeader != "No Selection" then
      drawPanelChrome(px, py, pw, ph)

      nvgFontSize(vg, 12.5f)
      nvgTextAlign(vg, NVG_ALIGN_LEFT | NVG_ALIGN_TOP)
      setFill(0.73f, 0.81f, 0.91f, 1.0f)
      nvgText(vg, px + CommandCard.PanelPadding.toFloat, py + 9f, data.cardHeader)

      val maxSlots: Int = CommandCard.Columns * CommandCard.Rows
      val bw: Float = CommandCard.ButtonWidth.toFloat
      val bh: Float = CommandCard.ButtonHeight.toFloat
      var idx: Int = 0
      while idx < data.cardButtons.size && idx < maxSlots do
        val btn: CardButton = data.cardButtons(idx)
        val (bxD, byD) = CommandCard.buttonOrigin(px.toDouble, py.toDouble, idx)
        val bx: Float = bxD.toFloat
        val by: Float = byD.toFloat

        if btn.enabled then setFill(0.11f, 0.15f, 0.21f, 0.95f)
        else setFill(0.085f, 0.095f, 0.12f, 0.84f)
        fillRoundRect(bx, by, bw, bh, 5f)

        if btn.enabled then setStroke(0.36f, 0.58f, 0.82f, 0.92f, 1.1f)
        else setStroke(0.27f, 0.29f, 0.33f, 0.68f, 1.0f)
        strokeRoundRect(bx, by, bw, bh, 5f)

        nvgFontSize(vg, 10.5f)
        nvgTextAlign(vg, NVG_ALIGN_LEFT | NVG_ALIGN_TOP)
        if btn.enabled then setFill(1.0f, 0.82f, 0.31f, 1.0f)
        else setFill(0.52f, 0.55f, 0.60f, 1.0f)
        nvgText(vg, bx + 6f, by + 5f, s"[${btn.hotkeyLabel}]")

        nvgFontSize(vg, 12.5f)
        if btn.enabled then setFill(0.93f, 0.96f, 1.0f, 1.0f)
        else setFill(0.52f, 0.55f, 0.60f, 1.0f)
        nvgText(vg, bx + 6f, by + 19f, btn.title)

        nvgFontSize(vg, 10.5f)
        btn.statusNote match
          case Some(note) =>
            setFill(1.0f, 0.43f, 0.39f, 1.0f)
            nvgText(vg, bx + 6f, by + 35f, note)
          case None if btn.costLabel.nonEmpty =>
            setFill(0.49f, 0.88f, 1.0f, 1.0f)
            nvgText(vg, bx + 6f, by + 35f, btn.costLabel)
          case None => ()
        idx += 1
  end drawCommandCard

  private def drawPanelChrome(x: Float, y: Float, w: Float, h: Float): Unit =
    setFill(0.045f, 0.065f, 0.09f, 0.90f)
    fillRoundRect(x, y, w, h, 8f)
    setStroke(0.27f, 0.34f, 0.44f, 0.92f, 1.5f)
    strokeRoundRect(x, y, w, h, 8f)
  end drawPanelChrome

  private def drawNetworkOverlay(
    width: Float,
    height: Float,
    status: NetworkStatus,
    showWaitOverlay: Boolean,
  ): Unit =
    val overlayOpt: Option[(String, Float, Float, Float)] = (status.tag: @switch) match
      case NetworkStatus.WaitingForTurnTag =>
        if showWaitOverlay then
          val tickVal: Long = status.asInstanceOf[NetworkStatus.WaitingForTurn].tick.value
          Some((s"Waiting for opponent (tick $tickVal)...", 1.0f, 0.78f, 0.27f))
        else None
      case NetworkStatus.DesyncedTag =>
        val tickVal: Long = status.asInstanceOf[NetworkStatus.Desynced].tick.value
        Some((s"DESYNC DETECTED at tick $tickVal", 1.0f, 0.36f, 0.36f))
      case NetworkStatus.DisconnectedTag =>
        val reason: String = status.asInstanceOf[NetworkStatus.Disconnected].reason
        Some((s"DISCONNECTED: $reason", 1.0f, 0.36f, 0.36f))
      case NetworkStatus.ConnectingTag | NetworkStatus.InLobbyTag | NetworkStatus.RunningTag =>
        None
      case other =>
        throw IllegalStateException(s"Unhandled NetworkStatus tag: $other")

    overlayOpt.foreach: (msg, r, g, b) =>
      val cy: Float = height * 0.5f
      nvgBeginPath(vg)
      nvgRect(vg, 0f, cy - 34f, width, 68f)
      setFill(0.04f, 0.055f, 0.08f, 0.92f)
      nvgFill(vg)
      nvgFontSize(vg, 22f)
      nvgTextAlign(vg, NVG_ALIGN_CENTER | NVG_ALIGN_MIDDLE)
      setFill(r, g, b, 1.0f)
      nvgText(vg, width * 0.5f, cy, msg)
  end drawNetworkOverlay

  private def drawMatchBanner(width: Float, height: Float, banner: MatchBanner): Unit =
    val toneRgb: (Float, Float, Float) = (banner.tone.tag: @switch) match
      case BannerTone.VictoryTag => GlHudRenderer.VictoryBannerRgb
      case BannerTone.DefeatTag  => GlHudRenderer.DefeatBannerRgb
      case BannerTone.DrawTag    => GlHudRenderer.DrawBannerRgb
      case other => throw IllegalStateException(s"Unhandled BannerTone tag: $other")
    val (r, g, b) = toneRgb
    val cy: Float = height * 0.5f
    nvgBeginPath(vg)
    nvgRect(vg, 0f, cy - 42f, width, 84f)
    setFill(0.04f, 0.055f, 0.08f, 0.92f)
    nvgFill(vg)

    nvgBeginPath(vg)
    nvgMoveTo(vg, 0f, cy - 42f)
    nvgLineTo(vg, width, cy - 42f)
    nvgMoveTo(vg, 0f, cy + 42f)
    nvgLineTo(vg, width, cy + 42f)
    setStroke(r, g, b, 0.90f, 2f)
    nvgStroke(vg)

    nvgFontSize(vg, 34f)
    nvgTextAlign(vg, NVG_ALIGN_CENTER | NVG_ALIGN_MIDDLE)
    setFill(r, g, b, 1.0f)
    nvgText(vg, width * 0.5f, cy, banner.message)
  end drawMatchBanner

end GlHudRenderer

object GlHudRenderer:
  inline val HudBarHeight = 40.0
  private inline val FontName = "hud"
  private inline val ToastHeight = 28.0f
  private inline val ToastGap = 8.0f
  private inline val BadgeFontSizePx = 13.0f
  private inline val BadgeCharWidthPx = 8.2f
  private inline val BadgePadXPx = 6.5f
  private inline val BadgeMinWidthPx = 34.0f
  private inline val BadgeHeightPx = 19.0f
  private inline val BadgeGapAboveBarPx = 2.9f
  private inline val BadgeCornerRadiusPx = 4.0f
  private inline val BadgeCullMarginPx = 60.0f

  /** Vertical distance in pixels from a building's bar anchor to the center of its saturation badge. */
  private[renderergl] def saturationBadgeOffsetPx(viewportHeightPx: Double): Float =
    BattlefieldPacker.barOuterHalfHeightPx(viewportHeightPx) + BadgeGapAboveBarPx + BadgeHeightPx * 0.5f
  end saturationBadgeOffsetPx

  /** End-of-match banner stroke/text colours (RGB) per `BannerTone`. */
  private val VictoryBannerRgb: (Float, Float, Float) = (0.31f, 1.0f, 0.47f)
  private val DefeatBannerRgb: (Float, Float, Float) = (1.0f, 0.36f, 0.36f)
  private val DrawBannerRgb: (Float, Float, Float) = (1.0f, 0.78f, 0.27f)

  private val SystemFontCandidates: Vector[String] = Vector(
    "C:/Windows/Fonts/consolab.ttf",
    "C:/Windows/Fonts/consola.ttf",
    "C:/Windows/Fonts/segoeuib.ttf",
    "C:/Windows/Fonts/arialbd.ttf",
    "/usr/share/fonts/truetype/dejavu/DejaVuSansMono-Bold.ttf",
    "/usr/share/fonts/truetype/dejavu/DejaVuSans-Bold.ttf",
    "/usr/share/fonts/truetype/liberation/LiberationMono-Bold.ttf",
    "/System/Library/Fonts/Supplemental/Courier New Bold.ttf",
    "/System/Library/Fonts/Supplemental/Arial Bold.ttf",
  )

  def findSystemFontPath(): Option[Path] =
    SystemFontCandidates.view.map(p => Path.of(p).nn).find(Files.isRegularFile(_))
  end findSystemFontPath

  def create(): GlHudRenderer =
    val vg: Long = NanoVGGL3.nvgCreate(NanoVGGL3.NVG_ANTIALIAS | NanoVGGL3.NVG_STENCIL_STROKES)
    if vg == 0L then throw IllegalStateException("Failed to initialize NanoVG OpenGL 3 context")

    val fontPath: Path = findSystemFontPath().getOrElse:
      NanoVGGL3.nvgDelete(vg)
      throw IllegalStateException(
        s"No HUD TrueType font found. Checked: ${SystemFontCandidates.mkString(", ")}",
      )
    val fontBytes: Array[Byte] = Files.readAllBytes(fontPath).nn
    val fontBuf: ByteBuffer = MemoryUtil.memAlloc(fontBytes.length)
    fontBuf.put(fontBytes)
    fontBuf.flip()

    val fontHandle: Int = nvgCreateFontMem(vg, FontName, fontBuf, false)
    if fontHandle < 0 then
      MemoryUtil.memFree(fontBuf)
      NanoVGGL3.nvgDelete(vg)
      throw IllegalStateException(s"NanoVG failed to load font: $fontPath")

    new GlHudRenderer(vg, fontBuf, NVGColor.malloc())
  end create

end GlHudRenderer
