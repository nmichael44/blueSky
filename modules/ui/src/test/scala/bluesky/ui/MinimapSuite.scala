package bluesky.ui

import munit.FunSuite

final class MinimapSuite extends FunSuite:
  private inline val Tolerance = 1e-6

  test("layoutFor preserves map aspect ratio, anchors at bottom-left, and scales with viewport"):
    val rect: MinimapRect = Minimap.layoutFor(1200.0, 820.0, mapWidth = 40, mapHeight = 28)
    val expectedMax: Double = Minimap.maxInnerExtent(1200.0, 820.0)
    assertEqualsDouble(rect.panelX, Minimap.PanelMargin, Tolerance)
    assertEqualsDouble(rect.panelBottom, 820.0 - Minimap.PanelMargin, Tolerance)
    assertEqualsDouble(rect.mapW / rect.mapH, 40.0 / 28.0, Tolerance)
    assertEqualsDouble(rect.mapW, expectedMax, Tolerance)
    assert(rect.mapH <= expectedMax + Tolerance)

    val hdSquare: MinimapRect = Minimap.layoutFor(1920.0, 1080.0, mapWidth = 160, mapHeight = 160)
    val qhdSquare: MinimapRect = Minimap.layoutFor(2560.0, 1440.0, mapWidth = 160, mapHeight = 160)
    val tiny: MinimapRect = Minimap.layoutFor(400.0, 300.0, mapWidth = 160, mapHeight = 160)
    val huge: MinimapRect = Minimap.layoutFor(5120.0, 2880.0, mapWidth = 160, mapHeight = 160)
    assertEqualsDouble(hdSquare.mapW, 1080.0 * Minimap.ViewportHeightFraction, Tolerance)
    assertEqualsDouble(hdSquare.mapH, hdSquare.mapW, Tolerance)
    assertEqualsDouble(qhdSquare.mapW, 1440.0 * Minimap.ViewportHeightFraction, Tolerance)
    assert(qhdSquare.mapW > hdSquare.mapW)
    assertEqualsDouble(tiny.mapW, Minimap.MinInnerExtent, Tolerance)
    assertEqualsDouble(huge.mapW, Minimap.MaxInnerExtent, Tolerance)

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

  test("jumpCameraTo focuses the clicked world position on large maps and respects elevated northern headroom"):
    val rect: MinimapRect = Minimap.layoutFor(1280.0, 820.0, mapWidth = 100, mapHeight = 100)
    val (mx, my) = Minimap.worldToMinimap(50.0, 48.0, rect)
    val jumped: Camera = Minimap.jumpCameraTo(mx, my, rect, 100, 100, Camera.Initial, maxGroundHeight = 0.0)
    assertEqualsDouble(jumped.focusX, 50.0, Tolerance)
    assertEqualsDouble(jumped.focusY, 48.0, Tolerance)

    // Clicking the northern edge with maxGroundHeight > 0 reaches further north than with flat ground
    val camWithHud: Camera = Camera(50.0, 50.0, Camera.DefaultDistance, Viewport(1280.0, 820.0, 40.0))
    val (topX, topY) = Minimap.worldToMinimap(50.0, 0.0, rect)
    val flatJump: Camera = Minimap.jumpCameraTo(topX, topY, rect, 100, 100, camWithHud, maxGroundHeight = 0.0)
    val highJump: Camera = Minimap.jumpCameraTo(topX, topY, rect, 100, 100, camWithHud, maxGroundHeight = 1.5)
    assert(highJump.focusY < flatJump.focusY, s"Expected further north focus: ${highJump.focusY} vs ${flatJump.focusY}")
    val topBuilding: ScreenPoint = highJump.project(50.0, 0.0, 1.5 + 2.0)
    assert(topBuilding.y >= camWithHud.viewport.topInsetPx - 1e-3, s"Covered by HUD bar: ${topBuilding.y}")

  test("clipToMap leaves inner polygons alone and trims outer ones to the map"):
    val inner: Vector[(Double, Double)] = Vector((2.0, 2.0), (8.0, 2.0), (6.0, 7.0), (4.0, 7.0))
    assertEquals(Minimap.clipToMap(inner, 10, 10), inner)

    val clipped: Vector[(Double, Double)] =
      Minimap.clipToMap(Vector((-5.0, 2.0), (15.0, 2.0), (8.0, 14.0), (2.0, 14.0)), 10, 10)
    assert(clipped.size >= 4)
    assert(clipped.forall((x, y) => x >= -Tolerance && x <= 10.0 + Tolerance && y >= 2.0 && y <= 10.0 + Tolerance))

    assertEquals(Minimap.clipToMap(inner.map((x, y) => (x + 50.0, y)), 10, 10), Vector.empty)

  test("overlapsPanel detects rectangles intersecting the minimap panel and ignores disjoint ones"):
    val rect: MinimapRect = Minimap.layoutFor(1280.0, 820.0, mapWidth = 160, mapHeight = 160)
    // Inside panel
    assert(rect.overlapsPanel(rect.panelX + 10.0, rect.panelY + 10.0, 40.0, 20.0))
    // Straddling the top edge of the panel
    assert(rect.overlapsPanel(rect.panelX + 10.0, rect.panelY - 10.0, 40.0, 20.0))
    // Straddling the right edge of the panel
    assert(rect.overlapsPanel(rect.panelRight - 5.0, rect.panelY + 10.0, 40.0, 20.0))
    // Strictly above or to the right of the panel
    assert(!rect.overlapsPanel(rect.panelX + 10.0, rect.panelY - 25.0, 40.0, 20.0))
    assert(!rect.overlapsPanel(rect.panelRight + 5.0, rect.panelY + 10.0, 40.0, 20.0))

end MinimapSuite
