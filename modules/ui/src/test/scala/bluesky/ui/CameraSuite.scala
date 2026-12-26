package bluesky.ui

import munit.FunSuite

final class CameraSuite extends FunSuite:

  private inline val Tolerance = 1e-9
  private inline val PixelTolerance = 1e-2
  private inline val MapWidth = 80
  private inline val MapHeight = 56
  private inline val MaxNorthOverscroll = 3.0

  private val viewport: Viewport = Viewport(1280.0, 820.0, 40.0)
  private val cam: Camera =
    Camera(focusX = 40.0, focusY = 28.0, distance = Camera.DefaultDistance, viewport = viewport)

  test("the focus point appears in the middle of the area below the HUD bar, at the zoom scale"):
    val p: ScreenPoint = cam.project(40.0, 28.0, 0.0)
    assertEqualsDouble(p.x, 640.0, Tolerance)
    assertEqualsDouble(p.y, 430.0, Tolerance)
    assertEqualsDouble(p.pixelsPerTile, cam.pixelsPerTile, Tolerance)

  test("ground footprint is resolution-independent across 16:9 resolutions"):
    val hd: Camera = Camera(40.0, 28.0, Camera.DefaultDistance, Viewport(1920.0, 1080.0, 0.0))
    val qhd: Camera = Camera(40.0, 28.0, Camera.DefaultDistance, Viewport(2560.0, 1440.0, 0.0))
    val uhd: Camera = Camera(40.0, 28.0, Camera.DefaultDistance, Viewport(3840.0, 2160.0, 0.0))
    for other <- Vector(qhd, uhd) do
      hd.groundFootprint.zip(other.groundFootprint).foreach:
        case ((x0, y0), (x1, y1)) =>
          assertEqualsDouble(x1, x0, Tolerance)
          assertEqualsDouble(y1, y0, Tolerance)
    assertEqualsDouble(qhd.pixelsPerTile / hd.pixelsPerTile, 1440.0 / 1080.0, Tolerance)
    assertEqualsDouble(uhd.pixelsPerTile / hd.pixelsPerTile, 2160.0 / 1080.0, Tolerance)

  test("worldToScreen and screenToWorld round-trip across the whole view"):
    for
      wx <- Vector(30.0, 40.0, 49.5)
      wy <- Vector(18.0, 28.0, 35.5)
    do
      val (sx, sy) = cam.worldToScreen(wx, wy)
      val (backX, backY) = cam.screenToWorld(sx, sy)
      assertEqualsDouble(backX, wx, Tolerance)
      assertEqualsDouble(backY, wy, Tolerance)

  test("perspective: north is up and smaller, height moves a point up the screen"):
    val north: ScreenPoint = cam.project(40.0, 20.0, 0.0)
    val south: ScreenPoint = cam.project(40.0, 34.0, 0.0)
    assert(north.y < south.y)
    assert(north.pixelsPerTile < south.pixelsPerTile)
    assert(cam.project(40.0, 28.0, 2.0).y < cam.project(40.0, 28.0, 0.0).y)

  test("viewProjection maps every point to the same pixel as project, with depth inside the clip range"):
    val m: Array[Float] = cam.viewProjection
    for
      wx <- Vector(28.0, 40.0, 51.0)
      wy <- Vector(16.0, 28.0, 36.0)
      wz <- Vector(0.0, 1.5, 3.0)
    do
      def clip(row: Int): Double = m(row) * wx + m(4 + row) * wy + m(8 + row) * wz + m(12 + row)
      val w: Double = clip(3)
      val expected: ScreenPoint = cam.project(wx, wy, wz)
      assertEqualsDouble((clip(0) / w + 1.0) * 0.5 * viewport.width, expected.x, PixelTolerance)
      assertEqualsDouble((1.0 - clip(1) / w) * 0.5 * viewport.height, expected.y, PixelTolerance)
      assert(math.abs(clip(2) / w) < 1.0)

  test("zoomAt keeps the ground point under the cursor anchored and clamps distance"):
    val (beforeX, beforeY) = cam.screenToWorld(400.0, 300.0)
    val zoomedIn: Camera = cam.zoomAt(1.5, 400.0, 300.0)
    val (afterX, afterY) = zoomedIn.screenToWorld(400.0, 300.0)
    assert(zoomedIn.distance < cam.distance)
    assertEqualsDouble(afterX, beforeX, Tolerance)
    assertEqualsDouble(afterY, beforeY, Tolerance)
    assertEqualsDouble(cam.zoomAt(100.0, 0.0, 0.0).distance, Camera.MinDistance, Tolerance)
    assertEqualsDouble(cam.zoomAt(0.001, 0.0, 0.0).distance, Camera.MaxDistance, Tolerance)

  test("dragGround keeps the grabbed ground point under the cursor"):
    val (grabbedX, grabbedY) = cam.screenToWorld(300.0, 250.0)
    val (x, y) = cam.dragGround(300.0, 250.0, 520.0, 610.0).screenToWorld(520.0, 610.0)
    assertEqualsDouble(x, grabbedX, Tolerance)
    assertEqualsDouble(y, grabbedY, Tolerance)

  test("clampedToMap keeps the view close to the map at every zoom, while map corners stay reachable"):
    for dist <- Vector(Camera.MinDistance, Camera.DefaultDistance, Camera.MaxDistance, 80.0) do
      val northWest: Camera =
        cam.copy(focusX = -100.0, focusY = -100.0, distance = dist).clampedToMap(MapWidth, MapHeight)
      val southEast: Camera =
        cam.copy(focusX = 500.0, focusY = 500.0, distance = dist).clampedToMap(MapWidth, MapHeight)
      val top: (Double, Double) = northWest.groundFootprint(0)
      val bottomLeft: (Double, Double) = northWest.groundFootprint(3)
      val bottomRight: (Double, Double) = southEast.groundFootprint(2)
      assert(top._2 >= -MaxNorthOverscroll, s"distance $dist shows too much space north of the map")
      assert(bottomRight._2 <= MapHeight + Tolerance, s"distance $dist shows space south of the map")
      assert(top._1 <= Tolerance && bottomLeft._1 <= Tolerance, s"distance $dist hides the west edge")
      assert(bottomRight._1 >= MapWidth - Tolerance, s"distance $dist hides the east edge")

  test("the HUD bar does not cover units and buildings at the northern edge of the map"):
    for dist <- Vector(Camera.MinDistance, Camera.DefaultDistance, Camera.MaxDistance) do
      val north: Camera =
        cam.copy(focusX = 40.0, focusY = -100.0, distance = dist).clampedToMap(MapWidth, MapHeight)
      val highest: ScreenPoint = north.project(40.0, 0.0, 2.0)
      assert(highest.y >= viewport.topInsetPx - Tolerance, s"Covered at distance $dist: ${highest.y}")

  test("clampedToMap zooms in on a super-wide window so the map still fills it"):
    val wide: Camera =
      Camera(40.0, 28.0, Camera.MaxDistance, Viewport(3840.0, 1080.0, 40.0)).clampedToMap(MapWidth, MapHeight)
    assertEqualsDouble(wide.pixelsPerTile, 3840.0 / MapWidth, Tolerance)

  test("clampedToMap preserves focus and distance on a collapsed/minimized viewport"):
    val minimized: Camera =
      Camera(focusX = 22.5, focusY = 19.0, distance = 24.0, viewport = Viewport(1.0, 1.0, 40.0))
        .clampedToMap(MapWidth, MapHeight)
    assertEqualsDouble(minimized.focusX, 22.5, Tolerance)
    assertEqualsDouble(minimized.focusY, 19.0, Tolerance)
    assertEqualsDouble(minimized.distance, 24.0, Tolerance)

    val restored: Camera = minimized.copy(viewport = viewport).clampedToMap(MapWidth, MapHeight)
    assertEqualsDouble(restored.focusX, 22.5, Tolerance)
    assertEqualsDouble(restored.focusY, 19.0, Tolerance)
    assertEqualsDouble(restored.distance, 24.0, Tolerance)

end CameraSuite
