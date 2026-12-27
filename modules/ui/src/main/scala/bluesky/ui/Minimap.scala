package bluesky.ui

/** Computed screen bounds for the bottom-left interactive minimap panel and its aspect-preserved map area. */
final case class MinimapRect(
  panelX: Double,
  panelY: Double,
  panelW: Double,
  panelH: Double,
  mapX: Double,
  mapY: Double,
  mapW: Double,
  mapH: Double,
  pxPerTile: Double,
):
  def panelRight: Double = panelX + panelW
  def panelBottom: Double = panelY + panelH

  /** Whether screen rectangle `(x, y, w, h)` intersects the minimap panel frame. */
  def overlapsPanel(x: Double, y: Double, w: Double, h: Double): Boolean =
    x < panelRight && x + w > panelX && y < panelBottom && y + h > panelY
  end overlapsPanel
end MinimapRect

/** Pure bottom-left tactical minimap layout, coordinate mapping, and camera jump helpers. */
object Minimap:
  inline val PanelMargin = 12.0
  inline val PanelPadding = 6.0
  inline val ViewportHeightFraction = 0.25
  inline val ViewportWidthFraction = 0.26
  inline val MinInnerExtent = 140.0
  inline val MaxInnerExtent = 520.0
  inline val ReferenceExtent = 220.0

  /** Maximum inner width and height (in screen pixels) for the minimap at the given viewport size. */
  def maxInnerExtent(canvasWidth: Double, canvasHeight: Double): Double =
    Math.clamp(
      math.min(canvasHeight * ViewportHeightFraction, canvasWidth * ViewportWidthFraction),
      MinInnerExtent,
      MaxInnerExtent,
    )
  end maxInnerExtent

  /** Computes the bottom-left minimap panel & inner map rectangle preserving the exact aspect ratio of `map`. */
  def layoutFor(canvasWidth: Double, canvasHeight: Double, mapWidth: Int, mapHeight: Int): MinimapRect =
    val safeW: Double = math.max(1.0, mapWidth.toDouble)
    val safeH: Double = math.max(1.0, mapHeight.toDouble)
    val maxExtent: Double = maxInnerExtent(canvasWidth, canvasHeight)
    val scale: Double = math.min(maxExtent / safeW, maxExtent / safeH)
    val innerW: Double = safeW * scale
    val innerH: Double = safeH * scale
    val panelW: Double = innerW + PanelPadding * 2.0
    val panelH: Double = innerH + PanelPadding * 2.0
    val panelX: Double = PanelMargin
    val panelY: Double = math.max(PanelMargin, canvasHeight - panelH - PanelMargin)
    MinimapRect(
      panelX = panelX,
      panelY = panelY,
      panelW = panelW,
      panelH = panelH,
      mapX = panelX + PanelPadding,
      mapY = panelY + PanelPadding,
      mapW = innerW,
      mapH = innerH,
      pxPerTile = scale,
    )
  end layoutFor

  /** Returns `true` if `(screenX, screenY)` lies inside the minimap panel frame. */
  def containsPoint(screenX: Double, screenY: Double, rect: MinimapRect): Boolean =
    screenX >= rect.panelX && screenX <= rect.panelRight &&
      screenY >= rect.panelY && screenY <= rect.panelBottom
  end containsPoint

  /** Converts a screen point on the minimap to clamped continuous world tile coordinates `(wx, wy)`. */
  def screenToWorld(
    screenX: Double,
    screenY: Double,
    rect: MinimapRect,
    mapWidth: Int,
    mapHeight: Int,
  ): (Double, Double) =
    val wx: Double = Math.clamp((screenX - rect.mapX) / rect.pxPerTile, 0.0, mapWidth.toDouble)
    val wy: Double = Math.clamp((screenY - rect.mapY) / rect.pxPerTile, 0.0, mapHeight.toDouble)
    (wx, wy)
  end screenToWorld

  /** Converts continuous world tile coordinates `(wx, wy)` to screen pixel coordinates inside the minimap. */
  def worldToMinimap(wx: Double, wy: Double, rect: MinimapRect): (Double, Double) =
    (rect.mapX + wx * rect.pxPerTile, rect.mapY + wy * rect.pxPerTile)
  end worldToMinimap

  /** Returns `camera` focused on the world location clicked/dragged at `(screenX, screenY)` on the minimap. */
  def jumpCameraTo(
    screenX: Double,
    screenY: Double,
    rect: MinimapRect,
    mapWidth: Int,
    mapHeight: Int,
    camera: Camera,
    maxGroundHeight: Double = 0.0,
  ): Camera =
    val (wx, wy) = screenToWorld(screenX, screenY, rect, mapWidth, mapHeight)
    camera.copy(focusX = wx, focusY = wy).clampedToMap(mapWidth, mapHeight, maxGroundHeight)
  end jumpCameraTo

  /** Clips a convex world-space polygon (such as the camera's ground footprint) to the map rectangle. */
  def clipToMap(polygon: Vector[(Double, Double)], mapWidth: Int, mapHeight: Int): Vector[(Double, Double)] =
    // Each inside-distance is linear along an edge, so its zero crossing is where the edge leaves the map.
    val insideDistances: Vector[((Double, Double)) => Double] =
      Vector(p => p._1, p => mapWidth.toDouble - p._1, p => p._2, p => mapHeight.toDouble - p._2)
    insideDistances.foldLeft(polygon): (points, inside) =>
      points.indices.toVector.flatMap: i =>
        val a: (Double, Double) = points(i)
        val b: (Double, Double) = points((i + 1) % points.size)
        val da: Double = inside(a)
        val db: Double = inside(b)
        val kept: Vector[(Double, Double)] = if da >= 0.0 then Vector(a) else Vector.empty
        if (da >= 0.0) == (db >= 0.0) then kept
        else
          val f: Double = da / (da - db)
          kept :+ (a._1 + (b._1 - a._1) * f, a._2 + (b._2 - a._2) * f)
  end clipToMap

end Minimap
