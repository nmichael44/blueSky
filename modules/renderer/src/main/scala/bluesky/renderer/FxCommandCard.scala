package bluesky.renderer

import bluesky.ui.{ CardButton, CommandCard }
import javafx.scene.canvas.GraphicsContext
import javafx.scene.paint.Color
import javafx.scene.text.Font

/** JavaFX Canvas renderer for the bottom-right RTS Command Card HUD and toast banner. */
object FxCommandCard:
  private inline val TitleFontSize = 12.0
  private inline val SubFontSize = 10.5
  private inline val HeaderFontSize = 12.0
  private inline val ToastFontSize = 13.0
  private inline val ToastHeight = 28.0
  private inline val ToastGap = 8.0
  private inline val ToastRadius = 6.0
  private inline val ToastTextOffsetY = 18.0
  private inline val PanelRadius = 8.0
  private inline val PanelBorderWidth = 1.5
  private inline val HeaderTextOffsetY = 12.0
  private inline val ButtonRadius = 5.0
  private inline val ButtonTextOffsetX = 6.0
  private inline val HotkeyTextOffsetY = 15.0
  private inline val TitleTextOffsetY = 31.0
  private inline val DetailTextOffsetY = 45.0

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

  /** Draws the Command Card panel (and optional toast message above it) at the bottom-right corner. */
  def draw(
    gc: GraphicsContext,
    canvasWidth: Double,
    canvasHeight: Double,
    header: String,
    buttons: Vector[CardButton],
    toastOpt: Option[String],
  ): Unit =
    val px: Double = CommandCard.panelLeft(canvasWidth)
    val py: Double = CommandCard.panelTop(canvasHeight)

    toastOpt.foreach: msg =>
      val ty: Double = py - ToastGap - ToastHeight
      gc.setFill(ToastBgColor)
      gc.fillRoundRect(px, ty, CommandCard.PanelWidth, ToastHeight, ToastRadius, ToastRadius)
      gc.setStroke(ErrorNoteColor)
      gc.setLineWidth(1.0)
      gc.strokeRoundRect(px, ty, CommandCard.PanelWidth, ToastHeight, ToastRadius, ToastRadius)
      gc.setFill(ToastTextColor)
      gc.setFont(ToastFont)
      gc.fillText(msg, px + CommandCard.PanelPadding, ty + ToastTextOffsetY)

    if buttons.nonEmpty || header != "No Selection" then
      gc.setFill(PanelBgColor)
      gc.fillRoundRect(px, py, CommandCard.PanelWidth, CommandCard.PanelHeight, PanelRadius, PanelRadius)
      gc.setStroke(PanelBorderColor)
      gc.setLineWidth(PanelBorderWidth)
      gc.strokeRoundRect(px, py, CommandCard.PanelWidth, CommandCard.PanelHeight, PanelRadius, PanelRadius)

      gc.setFill(HeaderTextColor)
      gc.setFont(HeaderFont)
      gc.fillText(header, px + CommandCard.PanelPadding, py + CommandCard.PanelPadding + HeaderTextOffsetY)

      val maxSlots: Int = CommandCard.Columns * CommandCard.Rows
      var idx: Int = 0
      while idx < buttons.size && idx < maxSlots do
        val btn: CardButton = buttons(idx)
        val (bx, by) = CommandCard.buttonOrigin(px, py, idx)
        gc.setFill(if btn.enabled then ButtonEnabledBg else ButtonDisabledBg)
        gc.fillRoundRect(bx, by, CommandCard.ButtonWidth, CommandCard.ButtonHeight, ButtonRadius, ButtonRadius)
        gc.setStroke(if btn.enabled then ButtonEnabledBorder else ButtonDisabledBorder)
        gc.setLineWidth(1.0)
        gc.strokeRoundRect(bx, by, CommandCard.ButtonWidth, CommandCard.ButtonHeight, ButtonRadius, ButtonRadius)

        gc.setFill(if btn.enabled then HotkeyBadgeColor else DisabledTextColor)
        gc.setFont(SubFont)
        gc.fillText(s"[${btn.hotkeyLabel}]", bx + ButtonTextOffsetX, by + HotkeyTextOffsetY)

        gc.setFill(if btn.enabled then TitleColor else DisabledTextColor)
        gc.setFont(TitleFont)
        gc.fillText(btn.title, bx + ButtonTextOffsetX, by + TitleTextOffsetY)

        btn.statusNote match
          case Some(note) =>
            gc.setFill(ErrorNoteColor)
            gc.setFont(SubFont)
            gc.fillText(note, bx + ButtonTextOffsetX, by + DetailTextOffsetY)
          case None if btn.costLabel.nonEmpty =>
            gc.setFill(CostColor)
            gc.setFont(SubFont)
            gc.fillText(btn.costLabel, bx + ButtonTextOffsetX, by + DetailTextOffsetY)
          case None => ()
        idx += 1
  end draw

end FxCommandCard
