package bluesky.renderergl

import bluesky.ui.UiKey
import munit.FunSuite
import org.lwjgl.glfw.GLFW.*

final class GlKeysSuite extends FunSuite:

  test("fromGlfwKey maps RTS hotkeys, digits, numpad digits, and Escape to UiKey"):
    assertEquals(GlKeys.fromGlfwKey(GLFW_KEY_Q), Some(UiKey.Q))
    assertEquals(GlKeys.fromGlfwKey(GLFW_KEY_W), Some(UiKey.W))
    assertEquals(GlKeys.fromGlfwKey(GLFW_KEY_A), Some(UiKey.A))
    assertEquals(GlKeys.fromGlfwKey(GLFW_KEY_H), Some(UiKey.H))
    assertEquals(GlKeys.fromGlfwKey(GLFW_KEY_P), Some(UiKey.P))
    assertEquals(GlKeys.fromGlfwKey(GLFW_KEY_F), Some(UiKey.F))
    assertEquals(GlKeys.fromGlfwKey(GLFW_KEY_ESCAPE), Some(UiKey.Escape))
    assertEquals(GlKeys.fromGlfwKey(GLFW_KEY_1), Some(UiKey.Digit1))
    assertEquals(GlKeys.fromGlfwKey(GLFW_KEY_KP_9), Some(UiKey.Digit9))
    assertEquals(GlKeys.fromGlfwKey(GLFW_KEY_Z), None)

end GlKeysSuite
