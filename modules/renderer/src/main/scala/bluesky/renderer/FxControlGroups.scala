package bluesky.renderer

import bluesky.core.model.EntityId
import bluesky.ui.ControlGroups
import javafx.scene.canvas.GraphicsContext
import javafx.scene.paint.Color
import javafx.scene.text.{ Font, FontWeight }

/** JavaFX Canvas renderer for the bottom control-group pill bar next to the minimap. */
object FxControlGroups:
  private inline val BadgeFontSize = 11.0
  private inline val CountFontSize = 12.0
  private inline val PillRadius = 5.0
  private inline val ActiveStrokeWidth = 1.8
  private inline val InactiveStrokeWidth = 1.2
  private inline val SlotLabelOffsetX = 5.0
  private inline val SlotLabelOffsetY = 13.0
  private inline val CountLabelOffsetX = 18.0
  private inline val CountLabelOffsetY = 25.0

  private val PillBgColor: Color = Color.rgb(14, 20, 28, 0.88)
  private val PillActiveBgColor: Color = Color.rgb(32, 54, 78, 0.94)
  private val PillBorderColor: Color = Color.rgb(78, 102, 134, 0.9)
  private val PillActiveBorderColor: Color = Color.rgb(90, 245, 140, 0.95)
  private val KeyLabelColor: Color = Color.rgb(255, 212, 82)
  private val CountLabelColor: Color = Color.rgb(235, 244, 255)

  private val BadgeFont: Font = Font.font("Monospaced", FontWeight.BOLD, BadgeFontSize)
  private val CountFont: Font = Font.font("Monospaced", FontWeight.BOLD, CountFontSize)

  /** Draws clickable control-group pills (`[1] 10`, `[2] 4`, ...) immediately to the right of the minimap. */
  def drawBar(
    gc: GraphicsContext,
    canvasHeight: Double,
    minimapRight: Double,
    controlGroups: ControlGroups,
    currentSelection: Set[EntityId],
  ): Unit =
    if !controlGroups.isEmpty then
      val barY: Double = canvasHeight - ControlGroups.BarMarginBottom - ControlGroups.PillHeight
      var x: Double = minimapRight + ControlGroups.BarMarginLeft
      controlGroups.groups.foreach: (slot, ids) =>
        val isActive: Boolean = currentSelection.nonEmpty && currentSelection == ids
        gc.setFill(if isActive then PillActiveBgColor else PillBgColor)
        gc.fillRoundRect(x, barY, ControlGroups.PillWidth, ControlGroups.PillHeight, PillRadius, PillRadius)
        gc.setStroke(if isActive then PillActiveBorderColor else PillBorderColor)
        gc.setLineWidth(if isActive then ActiveStrokeWidth else InactiveStrokeWidth)
        gc.strokeRoundRect(x, barY, ControlGroups.PillWidth, ControlGroups.PillHeight, PillRadius, PillRadius)

        gc.setFill(KeyLabelColor)
        gc.setFont(BadgeFont)
        gc.fillText(s"$slot", x + SlotLabelOffsetX, barY + SlotLabelOffsetY)

        gc.setFill(CountLabelColor)
        gc.setFont(CountFont)
        gc.fillText(s"${ids.size}", x + CountLabelOffsetX, barY + CountLabelOffsetY)
        x += ControlGroups.PillWidth + ControlGroups.PillGap
  end drawBar

end FxControlGroups
