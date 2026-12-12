package bluesky.renderer

import munit.FunSuite

final class MinimapSuite extends FunSuite:
  private inline val Tolerance = 1e-6

  test("layoutFor preserves map aspect ratio and anchors at bottom-left"):
    val rect: MinimapRect = Minimap.layoutFor(1200.0, 820.0, mapWidth = 40, mapHeight = 28)
    assertEqualsDouble(rect.panelX, Minimap.PanelMargin, Tolerance)
    assertEqualsDouble(rect.panelBottom, 820.0 - Minimap.PanelMargin, Tolerance)
    assertEqualsDouble(rect.mapW / rect.mapH, 40.0 / 28.0, Tolerance)
    assert(rect.mapW <= Minimap.MaxInnerWidth + Tolerance)
    assert(rect.mapH <= Minimap.MaxInnerHeight + Tolerance)

  test("worldToMinimap and screenToWorld round-trip and clamp to map bounds"):
    val rect: MinimapRect = Minimap.layoutFor(1200.0, 820.0, mapWidth = 64, mapHeight = 64)
    val (mx, my) = Minimap.worldToMinimap(20.0, 45.0, rect)
    assert(Minimap.containsPoint(mx, my, rect))
    val (wx, wy) = Minimap.screenToWorld(mx, my, rect, 64, 64)
    assertEqualsDouble(wx, 20.0, Tolerance)
    assertEqualsDouble(wy, 45.0, Tolerance)

    val (clampedLowX, clampedLowY) = Minimap.screenToWorld(0.0, 0.0, rect, 64, 64)
    assertEqualsDouble(clampedLowX, 0.0, Tolerance)
    assertEqualsDouble(clampedLowY, 0.0, Tolerance)

    val (clampedHighX, clampedHighY) = Minimap.screenToWorld(999.0, 999.0, rect, 64, 64)
    assertEqualsDouble(clampedHighX, 64.0, Tolerance)
    assertEqualsDouble(clampedHighY, 64.0, Tolerance)

  test("jumpCameraTo centers viewport on the clicked world position on large maps"):
    val rect: MinimapRect = Minimap.layoutFor(1200.0, 820.0, mapWidth = 100, mapHeight = 100)
    val (mx, my) = Minimap.worldToMinimap(50.0, 50.0, rect)
    val jumped: Camera = Minimap.jumpCameraTo(mx, my, rect, 100, 100, 1200.0, 820.0, Camera.Initial, topInsetPx = 40.0)
    val (centerWx, _) = jumped.screenToWorld(600.0, 410.0)
    assertEqualsDouble(centerWx, 50.0, 1e-3)

end MinimapSuite
