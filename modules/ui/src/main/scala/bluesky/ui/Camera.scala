package bluesky.ui

/** Window size in screen pixels; the top `topInsetPx` rows are covered by the HUD bar. */
final case class Viewport(width: Double, height: Double, topInsetPx: Double)

/** A world point projected to the screen, with the size of one tile at that depth. */
final case class ScreenPoint(x: Double, y: Double, pixelsPerTile: Double)

/** Immutable tilted RTS camera looking north and down at a focus point on the ground.
  *
  * World space is the simulation's: `x` east, `y` south, plus a render-only height `z` up, all in tiles. The yaw and
  * pitch are fixed. Zoom is the eye-to-focus `distance` in tiles, so the visible battlefield area is independent of
  * screen resolution (1080p, 1440p, 4K, or windowed all frame the same world height). The focus point appears in the
  * middle of the area below the HUD bar.
  */
final case class Camera(
  focusX: Double,
  focusY: Double,
  distance: Double,
  viewport: Viewport,
):
  import Camera.*

  private def focalPx: Double = viewport.height * 0.5 / HalfFovTan
  private def centerX: Double = viewport.width * 0.5
  private def centerY: Double = (viewport.topInsetPx + viewport.height) * 0.5

  /** Screen pixels per world tile at the ground focus point. */
  def pixelsPerTile: Double = focalPx / distance

  /** World position of the viewer. */
  def eye: (Double, Double, Double) = (focusX, focusY + distance * CosPitch, distance * SinPitch)

  /** Projects a world point at height `wz` to the screen. */
  def project(wx: Double, wy: Double, wz: Double): ScreenPoint =
    val south: Double = wy - focusY
    val depth: Double = math.max(MinDepth, distance - south * CosPitch - wz * SinPitch)
    val scale: Double = focalPx / depth
    ScreenPoint(
      x = centerX + (wx - focusX) * scale,
      y = centerY - (wz * CosPitch - south * SinPitch) * scale,
      pixelsPerTile = scale,
    )
  end project

  /** Projects a ground point at height `0` to the screen. */
  def worldToScreen(wx: Double, wy: Double): (Double, Double) =
    val p: ScreenPoint = project(wx, wy, 0.0)
    (p.x, p.y)
  end worldToScreen

  /** Projects a terrain or water surface point `(wx, wy)` at its visible height to the screen. */
  def worldToScreen(wx: Double, wy: Double, terrain: TerrainHeight): (Double, Double) =
    val p: ScreenPoint = project(wx, wy, terrain.surfaceHeightAt(wx, wy))
    (p.x, p.y)
  end worldToScreen

  /** Casts a ray through a screen point and returns where it hits the horizontal plane `z = planeZ`. */
  def screenToPlane(sx: Double, sy: Double, planeZ: Double): (Double, Double) =
    val right: Double = (sx - centerX) / focalPx
    val up: Double = (centerY - sy) / focalPx
    // The slope floor only matters for rays at or above the horizon, which the fixed pitch keeps off screen.
    val travel: Double = (distance * SinPitch - planeZ) / math.max(MinRaySlope, SinPitch - up * CosPitch)
    (focusX + travel * right, focusY + distance * CosPitch - travel * (CosPitch + up * SinPitch))
  end screenToPlane

  /** Casts a ray through a screen point and returns where it hits the `z = 0` plane. */
  def screenToWorld(sx: Double, sy: Double): (Double, Double) =
    screenToPlane(sx, sy, 0.0)
  end screenToWorld

  /** Casts a ray through a screen point and returns where it hits `terrain`. */
  def screenToWorld(sx: Double, sy: Double, terrain: TerrainHeight): (Double, Double) =
    if terrain.isFlat then screenToPlane(sx, sy, 0.0)
    else
      val right: Double = (sx - centerX) / focalPx
      val up: Double = (centerY - sy) / focalPx
      val (ex, ey, ez) = eye
      terrain.intersectRay(ex, ey, ez, right, -(CosPitch + up * SinPitch), -(SinPitch - up * CosPitch))
  end screenToWorld

  /** Ground corners of the visible area below the HUD bar: top-left, top-right, bottom-right, bottom-left. */
  def groundFootprint: Vector[(Double, Double)] =
    Vector(
      screenToWorld(0.0, viewport.topInsetPx),
      screenToWorld(viewport.width, viewport.topInsetPx),
      screenToWorld(viewport.width, viewport.height),
      screenToWorld(0.0, viewport.height),
    )
  end groundFootprint

  /** Moves the camera so the ground point under the `from` cursor position ends up under the `to` position. */
  def dragGround(fromX: Double, fromY: Double, toX: Double, toY: Double): Camera =
    val (x0, y0) = screenToWorld(fromX, fromY)
    val (x1, y1) = screenToWorld(toX, toY)
    panByTiles(x0 - x1, y0 - y1)
  end dragGround

  /** Moves the camera smoothly along the height plane of the visible surface point grabbed at `(fromX, fromY)`. */
  def dragGround(fromX: Double, fromY: Double, toX: Double, toY: Double, terrain: TerrainHeight): Camera =
    val (x0, y0) = screenToWorld(fromX, fromY, terrain)
    val planeZ: Double = terrain.surfaceHeightAt(x0, y0)
    val (x1, y1) = screenToPlane(toX, toY, planeZ)
    panByTiles(x0 - x1, y0 - y1)
  end dragGround

  def panByTiles(dxTiles: Double, dyTiles: Double): Camera =
    copy(focusX = focusX + dxTiles, focusY = focusY + dyTiles)
  end panByTiles

  /** Zooms smoothly while keeping the ground point under `(screenX, screenY)` anchored.
    *
    * A `factor` greater than `1.0` zooms in (smaller eye-to-focus `distance`); less than `1.0` zooms out.
    */
  def zoomAt(factor: Double, screenX: Double, screenY: Double): Camera =
    val (anchorX, anchorY) = screenToWorld(screenX, screenY)
    val zoomed: Camera = copy(distance = Math.clamp(distance / factor, MinDistance, MaxDistance))
    val (movedX, movedY) = zoomed.screenToWorld(screenX, screenY)
    zoomed.panByTiles(anchorX - movedX, anchorY - movedY)
  end zoomAt

  /** Zooms smoothly while keeping the 3D terrain or water surface point under `(screenX, screenY)` anchored. */
  def zoomAt(factor: Double, screenX: Double, screenY: Double, terrain: TerrainHeight): Camera =
    val (anchorX, anchorY) = screenToWorld(screenX, screenY, terrain)
    val anchorZ: Double = terrain.surfaceHeightAt(anchorX, anchorY)
    val zoomed: Camera = copy(distance = Math.clamp(distance / factor, MinDistance, MaxDistance))
    val (movedX, movedY) = zoomed.screenToPlane(screenX, screenY, anchorZ)
    zoomed.panByTiles(anchorX - movedX, anchorY - movedY)
  end zoomAt

  /** Clamps zoom and focus so the view stays on the map. */
  def clampedToMap(mapWidth: Int, mapHeight: Int): Camera =
    clampedToMap(mapWidth, mapHeight, 0.0)
  end clampedToMap

  /** Clamps zoom and focus so the view stays on the map, accounting for elevated terrain at the north edge.
    *
    * The visible ground is a trapezoid, wider at the top. Clamping by its narrow bottom edge keeps every map tile
    * reachable, at the cost of some empty space beside the map's edge in the upper corners. The view may also go
    * slightly past the northern edge, so that the HUD bar does not cover units and buildings standing there.
    */
  def clampedToMap(mapWidth: Int, mapHeight: Int, maxGroundHeight: Double): Camera =
    if viewport.width <= 0.0 || viewport.height <= viewport.topInsetPx then this
    else
      val unit: Camera = Camera(0.0, 0.0, 1.0, viewport)
      val (_, northPerDist) = unit.screenToWorld(centerX, viewport.topInsetPx)
      val (eastPerDist, southPerDist) = unit.screenToWorld(viewport.width, viewport.height)
      val maxWidthDistance: Double = mapWidth.toDouble * focalPx / viewport.width
      val maxHeightDistance: Double = mapHeight.toDouble / (southPerDist - northPerDist)
      val maxFitDistance: Double = math.min(maxWidthDistance, maxHeightDistance)
      val clampedDistance: Double = Math.clamp(math.min(distance, maxFitDistance), MinDistance, MaxDistance)

      val halfWidth: Double = eastPerDist * clampedDistance
      // A body at the northern edge is drawn above its ground point, as if it stood this much further north.
      val topRaySlope: Double = (centerY - viewport.topInsetPx) / focalPx
      val totalHeadroom: Double = NorthHeadroomTiles + math.max(0.0, maxGroundHeight)
      val headroom: Double =
        totalHeadroom * (CosPitch + topRaySlope * SinPitch) / (SinPitch - topRaySlope * CosPitch)
      val north: Double = -northPerDist * clampedDistance - headroom
      val south: Double = southPerDist * clampedDistance
      copy(
        focusX = clampOrCenter(focusX, halfWidth, mapWidth.toDouble - halfWidth),
        focusY = clampOrCenter(focusY, north, mapHeight.toDouble - south),
        distance = clampedDistance,
      )
  end clampedToMap

  /** Column-major OpenGL matrix from world space `(x, y, z, 1)` to clip space; agrees exactly with `project`.
    *
    * Returns a new array on every call, so it can go to OpenGL without a defensive copy.
    */
  def viewProjection: Array[Float] =
    val near: Double = distance * NearFraction
    val far: Double = distance * FarFraction
    val sx: Double = 2.0 * focalPx / viewport.width
    val sy: Double = 2.0 * focalPx / viewport.height
    val shift: Double = 1.0 - 2.0 * centerY / viewport.height
    val depthScale: Double = (far + near) / (far - near)
    val depthOffset: Double = -2.0 * far * near / (far - near)
    val wOffset: Double = distance + focusY * CosPitch
    Array(
      sx.toFloat,
      0.0f,
      0.0f,
      0.0f,
      0.0f,
      (-sy * SinPitch - shift * CosPitch).toFloat,
      (-depthScale * CosPitch).toFloat,
      (-CosPitch).toFloat,
      0.0f,
      (sy * CosPitch - shift * SinPitch).toFloat,
      (-depthScale * SinPitch).toFloat,
      (-SinPitch).toFloat,
      (-sx * focusX).toFloat,
      (sy * SinPitch * focusY + shift * wOffset).toFloat,
      (depthScale * wOffset + depthOffset).toFloat,
      wOffset.toFloat,
    )
  end viewProjection

end Camera

object Camera:
  /** Height-to-width ratio of a flat ground circle as seen on screen. */
  val GroundForeshortening: Double = math.sin(math.toRadians(PitchDegrees))

  inline val DefaultDistance = 28.0
  inline val MinDistance = 12.0
  inline val MaxDistance = 40.0

  private inline val PitchDegrees = 56.0
  private inline val VerticalFovDegrees = 35.0
  // As tall as the tallest building (see `BodyHeight`)
  private inline val NorthHeadroomTiles = 2.0
  private inline val MinDepth = 1e-3
  private inline val MinRaySlope = 1e-3
  // Depth range as fractions of the eye-to-focus distance
  private inline val NearFraction = 0.1
  private inline val FarFraction = 6.0

  private val SinPitch: Double = math.sin(math.toRadians(PitchDegrees))
  private val CosPitch: Double = math.cos(math.toRadians(PitchDegrees))
  private val HalfFovTan: Double = math.tan(math.toRadians(VerticalFovDegrees * 0.5))

  private val InitialViewport: Viewport = Viewport(1280.0, 820.0, 0.0)
  val Initial: Camera = Camera(0.0, 0.0, DefaultDistance, InitialViewport)

  private def clampOrCenter(value: Double, low: Double, high: Double): Double =
    if low >= high then (low + high) * 0.5 else Math.clamp(value, low, high)
  end clampOrCenter

end Camera
