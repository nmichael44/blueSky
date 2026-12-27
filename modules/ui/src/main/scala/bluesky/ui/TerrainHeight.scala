package bluesky.ui

import bluesky.core.world.{ StaticMap, TerrainKind, Tile }

/** Render-only continuous heightfield derived once per map from `StaticMap`.
  *
  * Subdivides every map tile `4x4` (0.25-tile vertex spacing) so:
  * - Walkable tiles stay flat at `elevation * ElevationStepHeight` (buildings, units, and rings sit solidly).
  * - Ramps (`TerrainKind.Unbuildable`) slope smoothly between adjacent elevations via harmonic relaxation, while flat
  *   unbuildable passes stay flat.
  * - Cliffs and low-ground rock walls (`TerrainKind.Blocked`) rise, and water basins sink, along smoothed distances to
  *   their border (`DistanceField`), so their outlines are curves and do not show the square tiles. All of that slope
  *   lies on tiles nobody can walk on.
  *
  * Both `TerrainMesh` (GPU rendering) and `heightAt` / `intersectRay` (CPU picking and placement) use the exact same
  * vertex grid and per-cell diagonal split so rendered geometry and picking agree everywhere.
  */
final class TerrainHeight private (
  val mapWidth: Int,
  val mapHeight: Int,
  val gridWidth: Int,
  val gridHeight: Int,
  private val heights: IArray[Float],
  val maxHeight: Double,
  val minHeight: Double,
):
  import TerrainHeight.*

  def isFlat: Boolean = maxHeight <= 0.0 && minHeight >= 0.0

  /** Height at grid vertex `(gx, gy)` where `gx in [0..gridWidth-1]`, `gy in [0..gridHeight-1]`. */
  def vertexHeight(gx: Int, gy: Int): Double =
    val cx: Int = Math.clamp(gx, 0, gridWidth - 1)
    val cy: Int = Math.clamp(gy, 0, gridHeight - 1)
    heights(cy * gridWidth + cx).toDouble
  end vertexHeight

  /** Raw vertex height array (`gridWidth * gridHeight` floats, row-major) for GPU mesh/texture upload. */
  def rawVertexHeights: IArray[Float] = heights

  /** Shared diagonal split for sub-cell `(gx, gy)`: `true` splits `(0,0)-(1,1)`, `false` splits `(1,0)-(0,1)`. */
  def split00To11(gx: Int, gy: Int): Boolean =
    val row0: Int = gy * gridWidth + gx
    val row1: Int = row0 + gridWidth
    val h00: Float = heights(row0)
    val h10: Float = heights(row0 + 1)
    val h01: Float = heights(row1)
    val h11: Float = heights(row1 + 1)
    math.abs(h00 - h11) <= math.abs(h10 - h01)
  end split00To11

  /** Exact terrain height in world tiles at `(wx, wy)`, matching the triangulated 3D terrain mesh. */
  def heightAt(wx: Double, wy: Double): Double =
    if isFlat then 0.0
    else
      val maxGx: Int = gridWidth - 2
      val maxGy: Int = gridHeight - 2
      val fx: Double = Math.clamp(wx * Subdivisions, 0.0, (gridWidth - 1).toDouble)
      val fy: Double = Math.clamp(wy * Subdivisions, 0.0, (gridHeight - 1).toDouble)
      val gx: Int = Math.clamp(math.floor(fx).toInt, 0, maxGx)
      val gy: Int = Math.clamp(math.floor(fy).toInt, 0, maxGy)
      val u: Double = fx - gx
      val v: Double = fy - gy

      val row0: Int = gy * gridWidth + gx
      val row1: Int = row0 + gridWidth
      val h00: Double = heights(row0).toDouble
      val h10: Double = heights(row0 + 1).toDouble
      val h01: Double = heights(row1).toDouble
      val h11: Double = heights(row1 + 1).toDouble

      if math.abs(h00 - h11) <= math.abs(h10 - h01) then
        if u >= v then h00 + u * (h10 - h00) + v * (h11 - h10)
        else h00 + u * (h11 - h01) + v * (h01 - h00)
      else if u + v <= 1.0 then h00 + u * (h10 - h00) + v * (h01 - h00)
      else h11 + (1.0 - u) * (h01 - h11) + (1.0 - v) * (h10 - h11)
  end heightAt

  /** Visible surface height in world tiles at `(wx, wy)` (clamped at `WaterLevel` over sunken water/lava basins). */
  def surfaceHeightAt(wx: Double, wy: Double): Double =
    math.max(WaterLevel, heightAt(wx, wy))
  end surfaceHeightAt

  /** Smoothed terrain reference height for flying units so they glide smoothly over cliffs without dipping in water. */
  def airFloorAt(wx: Double, wy: Double): Double =
    if isFlat then 0.0
    else
      def floorAt(px: Double, py: Double): Double = math.max(0.0, heightAt(px, py))
      val center: Double = floorAt(wx, wy)
      val avg: Double = (
        center +
          floorAt(wx + AirSampleRadius, wy) +
          floorAt(wx - AirSampleRadius, wy) +
          floorAt(wx, wy + AirSampleRadius) +
          floorAt(wx, wy - AirSampleRadius)
      ) * 0.2
      math.max(center, avg)
  end airFloorAt

  /** Intersects a downward ray `(origin + t * dir)` with the heightfield (or water surface) and returns `(wx, wy)`. */
  def intersectRay(
    ox: Double,
    oy: Double,
    oz: Double,
    dx: Double,
    dy: Double,
    dz: Double,
  ): (Double, Double) =
    val safeDz: Double = math.min(-MinDownwardSlope, dz)
    val tGround: Double = (0.0 - oz) / safeDz
    if isFlat then (ox + tGround * dx, oy + tGround * dy)
    else
      val floorZ: Double = math.min(0.0, math.max(WaterLevel, minHeight))
      val tTop: Double = math.max(0.0, (maxHeight - oz) / safeDz)
      val tEnd: Double = math.max(tTop, (floorZ - RayFloorEpsilon - oz) / safeDz)
      if oz + tTop * safeDz <= surfaceHeightAt(ox + tTop * dx, oy + tTop * dy) then
        (ox + tTop * dx, oy + tTop * dy)
      else
        val horizSpeed: Double = math.hypot(dx, dy)
        val stepParam: Double =
          if horizSpeed > 1e-6 then math.min(RayStepTiles / horizSpeed, (tEnd - tTop) / MinRaySteps)
          else (tEnd - tTop) / MinRaySteps
        val dt: Double = math.max(MinRayParamStep, stepParam)
        var prevT: Double = tTop
        var currT: Double = math.min(tEnd, prevT + dt)
        var hit: Boolean = false
        while !hit && prevT < tEnd do
          val rx: Double = ox + currT * dx
          val ry: Double = oy + currT * dy
          val rz: Double = oz + currT * safeDz
          if rz <= surfaceHeightAt(rx, ry) then hit = true
          else
            prevT = currT
            currT = math.min(tEnd, currT + dt)

        if !hit then (ox + tGround * dx, oy + tGround * dy)
        else
          var lo: Double = prevT
          var hi: Double = currT
          var iter: Int = 0
          while iter < BinaryRefineSteps do
            val mid: Double = (lo + hi) * 0.5
            if oz + mid * safeDz <= surfaceHeightAt(ox + mid * dx, oy + mid * dy) then hi = mid
            else lo = mid
            iter += 1
          val bestT: Double = (lo + hi) * 0.5
          (ox + bestT * dx, oy + bestT * dy)
  end intersectRay

end TerrainHeight

object TerrainHeight:
  inline val Subdivisions = 4
  inline val ElevationStepHeight = 1.5
  inline val WallRidgeHeight = 1.5
  inline val WaterLevel = -0.22
  private inline val AirSampleRadius = 0.85
  private inline val MinDownwardSlope = 1e-3
  private inline val RayStepTiles = 0.22
  private inline val MinRaySteps = 8.0
  private inline val MinRayParamStep = 1e-4
  private inline val RayFloorEpsilon = 1e-3
  private inline val BinaryRefineSteps = 12

  // Ramps
  private inline val MaxRelaxSweeps = 600
  private inline val RelaxTolerance = 1e-7

  // Cliffs: how far inside the blocked tiles (in tiles) the face starts and ends
  private inline val LowMargin = 0.12
  private inline val FaceStart = 0.04
  private inline val FaceEnd = 0.48
  private inline val ThinWallSlack = 0.30
  private inline val RidgeWobbleTiles = 0.16
  private inline val RidgeWobbleFreq = 0.9
  // Natural ridges bulge toward their middle
  private inline val MesaStart = 0.6
  private inline val MesaEnd = 2.4
  private inline val MesaBaseLift = 0.10
  private inline val MesaBroadAmp = 0.42
  private inline val RidgeNoiseFreq = 0.42

  // Water beds: depth at certain distances from the shore
  private inline val BeachEnd = 0.95
  private inline val BeachDepth = 0.46
  private inline val BasinEnd = 2.8
  private inline val BasinDepth = 0.72
  private inline val WaterSmoothShare = 0.75

  private inline val SmoothLimitTiles = 3.0f
  private inline val SmoothRadiusTiles = 0.5

  private inline val HashMulX = 374761393
  private inline val HashMulY = 668265263
  private inline val HashMixMul = 1274126177
  private inline val HashMask = 0x7fffffff
  private inline val HashHalfRange = 1073741823.5

  private inline val KindWalkable = 0
  private inline val KindRamp = 1
  private inline val KindBlocked = 2
  private inline val KindWater = 3

  /** Flat zero-height field used by unit tests and flat-ground callers. */
  val Flat: TerrainHeight =
    new TerrainHeight(1, 1, Subdivisions + 1, Subdivisions + 1, IArray.fill(FlatVertices)(0.0f), 0.0, 0.0)

  private inline val FlatVertices = (Subdivisions + 1) * (Subdivisions + 1)

  /** The one or two tiles touching grid line `g` along an axis with `tiles` tiles, as the first and last of them. */
  def firstTileAt(g: Int): Int =
    if g % Subdivisions == 0 then math.max(0, g / Subdivisions - 1) else g / Subdivisions
  end firstTileAt

  def lastTileAt(g: Int, tiles: Int): Int = math.min(tiles - 1, g / Subdivisions)

  /** Smoothed distance in tiles from every vertex to the border of a vertex set, negative inside the set. */
  def smoothDistance(gridWidth: Int, gridHeight: Int, inSet: Int => Boolean): IArray[Float] =
    smoothDistance(gridWidth, gridHeight, DistanceField.nearest(gridWidth, gridHeight, inSet))
  end smoothDistance

  private def smoothDistance(gridWidth: Int, gridHeight: Int, toSet: DistanceField.Nearest): IArray[Float] =
    val cells: IArray[Float] = DistanceField.smoothSigned(
      toSet,
      gridWidth,
      gridHeight,
      limit = SmoothLimitTiles * Subdivisions,
      blurRadius = math.round(SmoothRadiusTiles * Subdivisions).toInt,
    )
    // A loop, because `map` would box every one of several 100,000 numbers
    val tiles: Array[Float] = new Array[Float](cells.length)
    var i: Int = 0
    while i < tiles.length do
      tiles(i) = cells(i) / Subdivisions
      i += 1
    IArray.unsafeFromArray(tiles)
  end smoothDistance
  /** Builds a continuous 3D heightfield from `map`. */
  def fromMap(map: StaticMap): TerrainHeight =
    val gw: Int = map.width * Subdivisions + 1
    val gh: Int = map.height * Subdivisions + 1
    val count: Int = gw * gh
    val kind: Array[Byte] = new Array[Byte](count)
    val baseElev: Array[Int] = new Array[Int](count)
    val h: Array[Double] = new Array[Double](count)

    classifyVertices(map, gw, gh, kind, baseElev, h)
    relaxRamps(gw, gh, kind, h)
    raiseCliffs(gw, gh, kind, baseElev, h)
    if map.hasWater then sinkWater(gw, gh, kind, h)

    val floats: Array[Float] = new Array[Float](count)
    var maxH: Double = 0.0
    var minH: Double = 0.0
    var i: Int = 0
    while i < count do
      val v: Double = h(i)
      if v > maxH then maxH = v
      if v < minH then minH = v
      floats(i) = v.toFloat
      i += 1

    new TerrainHeight(map.width, map.height, gw, gh, IArray.unsafeFromArray(floats), maxH, minH)
  end fromMap

  /** Classifies every grid vertex by the 1..4 tiles touching it, and sets the height of walkable and ramp ones. */
  private def classifyVertices(
    map: StaticMap,
    gw: Int,
    gh: Int,
    kind: Array[Byte],
    baseElev: Array[Int],
    h: Array[Double],
  ): Unit =
    var gy: Int = 0
    while gy < gh do
      var gx: Int = 0
      while gx < gw do
        var hasWalkable: Boolean = false
        var hasRamp: Boolean = false
        var hasSolidBlocked: Boolean = false
        var minWalkableElev: Int = Int.MaxValue
        var maxTileElev: Int = 0

        var ty: Int = firstTileAt(gy)
        while ty <= lastTileAt(gy, map.height) do
          var tx: Int = firstTileAt(gx)
          while tx <= lastTileAt(gx, map.width) do
            val tile: Tile = map.tiles(map.indexOf(tx, ty))
            if tile.elevation > maxTileElev then maxTileElev = tile.elevation
            if !tile.isWater then
              val tag: Int = tile.terrain.tag
              if tag == TerrainKind.WalkableTag then
                hasWalkable = true
                if tile.elevation < minWalkableElev then minWalkableElev = tile.elevation
              else if tag == TerrainKind.UnbuildableTag then hasRamp = true
              else hasSolidBlocked = true
            tx += 1
          ty += 1

        val idx: Int = gy * gw + gx
        baseElev(idx) = maxTileElev
        if hasWalkable then
          kind(idx) = KindWalkable.toByte
          h(idx) = minWalkableElev.toDouble * ElevationStepHeight
        else if hasRamp then
          kind(idx) = KindRamp.toByte
          h(idx) = maxTileElev.toDouble * ElevationStepHeight
        else kind(idx) = (if hasSolidBlocked then KindBlocked else KindWater).toByte
        gx += 1
      gy += 1
  end classifyVertices

  /** Slopes ramps evenly between the walkable ground at their ends (harmonic relaxation). */
  private def relaxRamps(gw: Int, gh: Int, kind: Array[Byte], h: Array[Double]): Unit =
    val ramps: Array[Int] = kind.indices.filter(kind(_) == KindRamp).toArray
    var sweep: Int = 0
    var largestChange: Double = Double.MaxValue
    while sweep < MaxRelaxSweeps && largestChange > RelaxTolerance do
      largestChange = 0.0
      var r: Int = 0
      while r < ramps.length do
        // Sweeping back and forth spreads changes evenly from both ends
        val idx: Int = if (sweep & 1) == 0 then ramps(r) else ramps(ramps.length - 1 - r)
        val gx: Int = idx % gw
        val gy: Int = idx / gw
        var sum: Double = 0.0
        var neighbors: Int = 0
        def add(n: Int): Unit =
          if kind(n) == KindWalkable || kind(n) == KindRamp then
            sum += h(n)
            neighbors += 1
        end add
        if gx > 0 then add(idx - 1)
        if gx + 1 < gw then add(idx + 1)
        if gy > 0 then add(idx - gw)
        if gy + 1 < gh then add(idx + gw)
        if neighbors > 0 then
          val next: Double = sum / neighbors
          largestChange = math.max(largestChange, math.abs(next - h(idx)))
          h(idx) = next
        r += 1
      sweep += 1
  end relaxRamps

  /** Raises blocked vertices from the ground at their foot to the top of their cliff or ridge. */
  private def raiseCliffs(gw: Int, gh: Int, kind: Array[Byte], baseElev: Array[Int], h: Array[Double]): Unit =
    val count: Int = gw * gh
    def topOf(idx: Int): Double =
      if baseElev(idx) > 0 then baseElev(idx) * ElevationStepHeight else WallRidgeHeight
    end topOf
    val tops: Vector[Double] =
      (0 until count).iterator.filter(kind(_) == KindBlocked).map(topOf).toSet.toVector.sorted

    tops.foreach: top =>
      def isLower(i: Int): Boolean =
        val height: Double = if kind(i) == KindBlocked then topOf(i) else if kind(i) == KindWater then 0.0 else h(i)
        height < top - LowMargin
      end isLower
      val foot: DistanceField.Nearest = DistanceField.nearest(gw, gh, isLower)
      val smooth: IArray[Float] = smoothDistance(gw, gh, foot)
      var idx: Int = 0
      while idx < count do
        if kind(idx) == KindBlocked && topOf(idx) == top then
          val wx: Double = (idx % gw).toDouble / Subdivisions
          val wy: Double = (idx / gw).toDouble / Subdivisions
          val source: Int = foot.indices(idx)
          val footHeight: Double =
            if source < 0 then top
            else if kind(source) == KindWater then 0.0
            else if kind(source) == KindBlocked then topOf(source)
            else h(source)
          val exact: Double = foot.distances(idx).toDouble / Subdivisions
          val curved: Double = smooth(idx).toDouble
          val isRidge: Boolean = baseElev(idx) <= 0
          val wobble: Double =
            if isRidge then (smoothNoise(wx * RidgeWobbleFreq, wy * RidgeWobbleFreq) - 0.5) * RidgeWobbleTiles else 0.0
          // The smoothed distance is too small on walls one tile thick, so it may not fall far below the exact one
          val inside: Double = math.max(curved + wobble, exact - ThinWallSlack)
          val face: Double = smoothstep(FaceStart, FaceEnd, inside)
          val bulge: Double =
            if !isRidge then 0.0
            else
              val broad: Double = smoothNoise(wx * RidgeNoiseFreq, wy * RidgeNoiseFreq)
              smoothstep(MesaStart, MesaEnd, curved) * (MesaBaseLift + broad * MesaBroadAmp)
          h(idx) = footHeight + (top - footHeight) * face + bulge
        idx += 1
  end raiseCliffs

  /** Sinks water vertices into a basin with a shallow beach along its curved shore. */
  private def sinkWater(gw: Int, gh: Int, kind: Array[Byte], h: Array[Double]): Unit =
    val count: Int = gw * gh
    val toLand: DistanceField.Nearest = DistanceField.nearest(gw, gh, kind(_) != KindWater)
    val smooth: IArray[Float] = smoothDistance(gw, gh, toLand)
    var idx: Int = 0
    while idx < count do
      if kind(idx) == KindWater then
        val exact: Double = toLand.distances(idx).toDouble / Subdivisions
        val offshore: Double = math.max(0.0, WaterSmoothShare * smooth(idx) + (1.0 - WaterSmoothShare) * exact)
        h(idx) = -BeachDepth * math.min(1.0, offshore / BeachEnd) -
          BasinDepth * smoothstep(BeachEnd * 0.8, BasinEnd, offshore)
      idx += 1
  end sinkWater

  private def smoothstep(low: Double, high: Double, x: Double): Double =
    val t: Double = Math.clamp((x - low) / (high - low), 0.0, 1.0)
    t * t * (3.0 - 2.0 * t)
  end smoothstep

  /** Deterministic signed noise in `[-1.0, 1.0]` per lattice point. */
  private def signedHash(x: Int, y: Int): Double =
    var n: Int = x * HashMulX + y * HashMulY
    n = (n ^ (n >>> 13)) * HashMixMul
    n = n ^ (n >>> 16)
    ((n & HashMask).toDouble / HashHalfRange) - 1.0
  end signedHash

  /** Smooth deterministic noise in `[0.0, 1.0]` with one lattice point per unit. */
  def smoothNoise(sx: Double, sy: Double): Double =
    val ix: Int = math.floor(sx).toInt
    val iy: Int = math.floor(sy).toInt
    val fx: Double = sx - ix
    val fy: Double = sy - iy
    val ux: Double = fx * fx * (3.0 - 2.0 * fx)
    val uy: Double = fy * fy * (3.0 - 2.0 * fy)
    val a: Double = signedHash(ix, iy) * 0.5 + 0.5
    val b: Double = signedHash(ix + 1, iy) * 0.5 + 0.5
    val c: Double = signedHash(ix, iy + 1) * 0.5 + 0.5
    val d: Double = signedHash(ix + 1, iy + 1) * 0.5 + 0.5
    val top: Double = a + (b - a) * ux
    val bot: Double = c + (d - c) * ux
    top + (bot - top) * uy
  end smoothNoise

end TerrainHeight
