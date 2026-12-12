package bluesky.renderer

import munit.FunSuite

final class CameraSuite extends FunSuite:

  private inline val Tolerance = 1e-9
  private inline val TestWorldX = 12.5
  private inline val TestWorldY = 7.25
  private inline val ZoomAnchorScreenX = 400.0
  private inline val ZoomAnchorScreenY = 300.0
  private inline val ZoomFactor = 1.5
  private inline val HugeZoomIn = 100.0
  private inline val HugeZoomOut = 0.001

  test("worldToScreen and screenToWorld round-trip accurately"):
    val cam: Camera = Camera(originX = 3.0, originY = 2.0, pixelsPerTile = 32.0)
    val (sx, sy) = cam.worldToScreen(TestWorldX, TestWorldY)
    val (wx, wy) = cam.screenToWorld(sx, sy)
    assertEqualsDouble(wx, TestWorldX, Tolerance)
    assertEqualsDouble(wy, TestWorldY, Tolerance)

  test("zoomAt keeps the world coordinate under the cursor anchored"):
    val cam: Camera = Camera.Initial
    val (beforeWx, beforeWy) = cam.screenToWorld(ZoomAnchorScreenX, ZoomAnchorScreenY)
    val zoomed: Camera = cam.zoomAt(ZoomFactor, ZoomAnchorScreenX, ZoomAnchorScreenY)
    val (afterWx, afterWy) = zoomed.screenToWorld(ZoomAnchorScreenX, ZoomAnchorScreenY)
    assertEqualsDouble(afterWx, beforeWx, Tolerance)
    assertEqualsDouble(afterWy, beforeWy, Tolerance)

  test("zoomAt clamps scale to [MinPixelsPerTile, MaxPixelsPerTile]"):
    val maxZoomed: Camera = Camera.Initial.zoomAt(HugeZoomIn, 0.0, 0.0)
    val minZoomed: Camera = Camera.Initial.zoomAt(HugeZoomOut, 0.0, 0.0)
    assertEqualsDouble(maxZoomed.pixelsPerTile, Camera.MaxPixelsPerTile, Tolerance)
    assertEqualsDouble(minZoomed.pixelsPerTile, Camera.MinPixelsPerTile, Tolerance)

  test("centeredOn centers small maps evenly and clamps large maps to map bounds"):
    // Small map (40x28 at 28 px/tile = 1120x784) fits inside 1200x820 -> symmetric centering for both players
    val p1Small: Camera = Camera.centeredOn(8.0, 10.0, 40, 28, 1200.0, 820.0, topInsetPx = 32.0)
    val p2Small: Camera = Camera.centeredOn(32.0, 10.0, 40, 28, 1200.0, 820.0, topInsetPx = 32.0)
    assertEqualsDouble(p1Small.originX, p2Small.originX, Tolerance)
    assertEqualsDouble(p1Small.originY, p2Small.originY, Tolerance)
    val (leftEdgePx, _) = p1Small.worldToScreen(0.0, 0.0)
    val (rightEdgePx, _) = p1Small.worldToScreen(40.0, 0.0)
    assertEqualsDouble(leftEdgePx, 1200.0 - rightEdgePx, Tolerance)

    // Large map (100x100) clamps to [0, mapWidth - viewTilesW] instead of showing void past map edge
    val p2Large: Camera = Camera.centeredOn(95.0, 95.0, 100, 100, 1200.0, 820.0)
    val (rightLargePx, _) = p2Large.worldToScreen(100.0, 0.0)
    assertEqualsDouble(rightLargePx, 1200.0, Tolerance)

  test("clampedToMap adjusts right-aligned camera and auto-scales on ultrawide maximize so no void appears"):
    val initialP2: Camera = Camera.centeredOn(70.0, 28.0, 80, 56, 1200.0, 820.0, topInsetPx = 40.0)
    val widened: Camera = initialP2.clampedToMap(80, 56, 1920.0, 1080.0, topInsetPx = 40.0)
    val (rightEdgePx, _) = widened.worldToScreen(80.0, 0.0)
    assertEqualsDouble(rightEdgePx, 1920.0, Tolerance)

    // Ultrawide / 2560x1440 monitor wider than 80*28=2240px scales pixelsPerTile up so map fills edge-to-edge
    val ultrawide: Camera = initialP2.clampedToMap(80, 56, 2560.0, 1440.0, topInsetPx = 40.0)
    val (leftUwPx, _) = ultrawide.worldToScreen(0.0, 0.0)
    val (rightUwPx, _) = ultrawide.worldToScreen(80.0, 0.0)
    assertEqualsDouble(leftUwPx, 0.0, Tolerance)
    assertEqualsDouble(rightUwPx, 2560.0, Tolerance)
    assert(ultrawide.pixelsPerTile >= 32.0 - Tolerance)

end CameraSuite
