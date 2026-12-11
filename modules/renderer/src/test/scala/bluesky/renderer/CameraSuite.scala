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

end CameraSuite
