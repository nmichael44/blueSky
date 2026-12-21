package bluesky.renderer

import bluesky.ui.UiKey
import javafx.scene.input.KeyCode
import munit.FunSuite

final class FxKeysSuite extends FunSuite:

  test("fromKeyCode maps digit, numpad, and RTS command keys to UiKey"):
    assertEquals(FxKeys.fromKeyCode(KeyCode.DIGIT1), Some(UiKey.Digit1))
    assertEquals(FxKeys.fromKeyCode(KeyCode.NUMPAD9), Some(UiKey.Digit9))
    assertEquals(FxKeys.fromKeyCode(KeyCode.Q), Some(UiKey.Q))
    assertEquals(FxKeys.fromKeyCode(KeyCode.A), Some(UiKey.A))
    assertEquals(FxKeys.fromKeyCode(KeyCode.ESCAPE), Some(UiKey.Escape))
    assertEquals(FxKeys.fromKeyCode(KeyCode.Z), None)

end FxKeysSuite
