package bluesky.renderergl

import bluesky.ui.UiKey
import org.lwjgl.glfw.GLFW.*
import scala.annotation.switch

/** Translates GLFW key codes into presentation-agnostic `bluesky.ui.UiKey` values. */
object GlKeys:

  def fromGlfwKey(key: Int): Option[UiKey] =
    (key: @switch) match
      case GLFW_KEY_Q                  => Some(UiKey.Q)
      case GLFW_KEY_W                  => Some(UiKey.W)
      case GLFW_KEY_E                  => Some(UiKey.E)
      case GLFW_KEY_R                  => Some(UiKey.R)
      case GLFW_KEY_A                  => Some(UiKey.A)
      case GLFW_KEY_S                  => Some(UiKey.S)
      case GLFW_KEY_H                  => Some(UiKey.H)
      case GLFW_KEY_P                  => Some(UiKey.P)
      case GLFW_KEY_F                  => Some(UiKey.F)
      case GLFW_KEY_T                  => Some(UiKey.T)
      case GLFW_KEY_C                  => Some(UiKey.C)
      case GLFW_KEY_ESCAPE             => Some(UiKey.Escape)
      case GLFW_KEY_1 | GLFW_KEY_KP_1  => Some(UiKey.Digit1)
      case GLFW_KEY_2 | GLFW_KEY_KP_2  => Some(UiKey.Digit2)
      case GLFW_KEY_3 | GLFW_KEY_KP_3  => Some(UiKey.Digit3)
      case GLFW_KEY_4 | GLFW_KEY_KP_4  => Some(UiKey.Digit4)
      case GLFW_KEY_5 | GLFW_KEY_KP_5  => Some(UiKey.Digit5)
      case GLFW_KEY_6 | GLFW_KEY_KP_6  => Some(UiKey.Digit6)
      case GLFW_KEY_7 | GLFW_KEY_KP_7  => Some(UiKey.Digit7)
      case GLFW_KEY_8 | GLFW_KEY_KP_8  => Some(UiKey.Digit8)
      case GLFW_KEY_9 | GLFW_KEY_KP_9  => Some(UiKey.Digit9)
      case _                           => None
  end fromGlfwKey

end GlKeys
