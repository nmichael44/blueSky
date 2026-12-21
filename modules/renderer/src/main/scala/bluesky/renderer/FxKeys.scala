package bluesky.renderer

import bluesky.ui.UiKey
import javafx.scene.input.KeyCode

/** Translates JavaFX `KeyCode` inputs into presentation-agnostic `bluesky.ui.UiKey` values. */
object FxKeys:
  private given CanEqual[KeyCode, KeyCode] = CanEqual.derived

  def fromKeyCode(key: KeyCode): Option[UiKey] =
    key match
      case KeyCode.Q                        => Some(UiKey.Q)
      case KeyCode.W                        => Some(UiKey.W)
      case KeyCode.E                        => Some(UiKey.E)
      case KeyCode.R                        => Some(UiKey.R)
      case KeyCode.A                        => Some(UiKey.A)
      case KeyCode.S                        => Some(UiKey.S)
      case KeyCode.H                        => Some(UiKey.H)
      case KeyCode.P                        => Some(UiKey.P)
      case KeyCode.F                        => Some(UiKey.F)
      case KeyCode.T                        => Some(UiKey.T)
      case KeyCode.ESCAPE                   => Some(UiKey.Escape)
      case KeyCode.DIGIT1 | KeyCode.NUMPAD1 => Some(UiKey.Digit1)
      case KeyCode.DIGIT2 | KeyCode.NUMPAD2 => Some(UiKey.Digit2)
      case KeyCode.DIGIT3 | KeyCode.NUMPAD3 => Some(UiKey.Digit3)
      case KeyCode.DIGIT4 | KeyCode.NUMPAD4 => Some(UiKey.Digit4)
      case KeyCode.DIGIT5 | KeyCode.NUMPAD5 => Some(UiKey.Digit5)
      case KeyCode.DIGIT6 | KeyCode.NUMPAD6 => Some(UiKey.Digit6)
      case KeyCode.DIGIT7 | KeyCode.NUMPAD7 => Some(UiKey.Digit7)
      case KeyCode.DIGIT8 | KeyCode.NUMPAD8 => Some(UiKey.Digit8)
      case KeyCode.DIGIT9 | KeyCode.NUMPAD9 => Some(UiKey.Digit9)
      case _                                => None
  end fromKeyCode

end FxKeys
