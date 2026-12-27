package bluesky.ui

import bluesky.core.world.{ StaticMap, TerrainKind, Tile }

/** Render-only continuous heightfield derived once per map from `StaticMap`.
  *
  * Subdivides every map tile `2x2` (0.5-tile vertex spacing) so:
  * - Walkable tiles stay flat at `elevation * ElevationStepHeight` (buildings, units, and rings sit solidly).
  * - Ramps (`TerrainKind.Unbuildable`) slope smoothly between adjacent elevations via harmonic relaxation, while flat
  *   unbuildable passes stay flat.
  * - Cliffs and low-ground rock walls (`TerrainKind.Blocked`) rise into sculpted 3D escarpments and ridges with
  *   deterministic organic rock variation.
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
  inline val Subdivisions = 2
  inline val ElevationStepHeight = 1.5
  inline val WallRidgeHeight = 1.5
  inline val WaterLevel = -0.22
  private inline val WaterShallowDepth = -0.46
  private inline val WaterMidDepth = -0.82
  private inline val WaterDeepDepth = -1.16
  private inline val WaterBedCragAmp = 0.06
  private inline val WaterSmoothPasses = 4
  private inline val AirSampleRadius = 0.85
  private inline val RelaxIterations = 56
  private inline val MinDownwardSlope = 1e-3
  private inline val RayStepTiles = 0.22
  private inline val MinRaySteps = 8.0
  private inline val MinRayParamStep = 1e-4
  private inline val RayFloorEpsilon = 1e-3
  private inline val BinaryRefineSteps = 12
  private inline val LowMargin = 0.12
  private inline val SingleTileCliffShare = 0.66
  private inline val SingleTileCragAmp = 0.14
  private inline val OuterCliffShare = 0.72
  private inline val RampWallClearance = 0.55
  private inline val OuterCragAmp = 0.16
  private inline val OuterTopOvershoot = 0.08
  private inline val PlateauRimLift = 0.03
  private inline val PlateauRimCragAmp = 0.05
  private inline val MesaBaseLift = 0.14
  private inline val MesaBroadAmp = 0.28
  private inline val MesaCragAmp = 0.10
  private inline val RidgeNoiseFreq = 0.28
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
    new TerrainHeight(1, 1, 3, 3, IArray.fill(9)(0.0f), 0.0, 0.0)

  /** Builds a continuous 3D heightfield from `map`. */
  def fromMap(map: StaticMap): TerrainHeight =
    val gw: Int = map.width * Subdivisions + 1
    val gh: Int = map.height * Subdivisions + 1
    val count: Int = gw * gh
    val kind: Array[Byte] = new Array[Byte](count)
    val baseElev: Array[Int] = new Array[Int](count)
    val h: Array[Double] = new Array[Double](count)

    // Step 1: Classify every grid vertex by the 1..4 tiles touching it.
    var gy: Int = 0
    while gy < gh do
      val tyMin: Int = if (gy & 1) == 0 then math.max(0, (gy >> 1) - 1) else gy >> 1
      val tyMax: Int = if (gy & 1) == 0 then math.min(map.height - 1, gy >> 1) else gy >> 1
      var gx: Int = 0
      while gx < gw do
        val txMin: Int = if (gx & 1) == 0 then math.max(0, (gx >> 1) - 1) else gx >> 1
        val txMax: Int = if (gx & 1) == 0 then math.min(map.width - 1, gx >> 1) else gx >> 1

        var hasWalkable: Boolean = false
        var hasRamp: Boolean = false
        var hasSolidBlocked: Boolean = false
        var hasWater: Boolean = false
        var minWalkableElev: Int = Int.MaxValue
        var maxTileElev: Int = 0

        var ty: Int = tyMin
        while ty <= tyMax do
          var tx: Int = txMin
          while tx <= txMax do
            val tile: Tile = map.tiles(map.indexOf(tx, ty))
            if tile.elevation > maxTileElev then maxTileElev = tile.elevation
            if tile.isWater then hasWater = true
            else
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
        else if hasSolidBlocked then
          kind(idx) = KindBlocked.toByte
          h(idx) = 0.0
        else if hasWater then
          kind(idx) = KindWater.toByte
          h(idx) = WaterShallowDepth
        else
          kind(idx) = KindWalkable.toByte
          h(idx) = 0.0
        gx += 1
      gy += 1

    // Step 2: Smoothly interpolate ramp vertices via harmonic relaxation over walkable & ramp neighbors.
    val nextH: Array[Double] = h.clone()
    var iter: Int = 0
    while iter < RelaxIterations do
      var ry: Int = 0
      while ry < gh do
        val rowOff: Int = ry * gw
        var rx: Int = 0
        while rx < gw do
          val idx: Int = rowOff + rx
          if kind(idx) == KindRamp then
            var sum: Double = 0.0
            var nCount: Int = 0
            if rx > 0 && (kind(idx - 1) == KindWalkable || kind(idx - 1) == KindRamp) then
              sum += h(idx - 1)
              nCount += 1
            if rx + 1 < gw && (kind(idx + 1) == KindWalkable || kind(idx + 1) == KindRamp) then
              sum += h(idx + 1)
              nCount += 1
            if ry > 0 && (kind(idx - gw) == KindWalkable || kind(idx - gw) == KindRamp) then
              sum += h(idx - gw)
              nCount += 1
            if ry + 1 < gh && (kind(idx + gw) == KindWalkable || kind(idx + gw) == KindRamp) then
              sum += h(idx + gw)
              nCount += 1
            if nCount > 0 then nextH(idx) = sum / nCount.toDouble
          rx += 1
        ry += 1
      System.arraycopy(nextH, 0, h, 0, count)
      iter += 1

    // Step 3: Sculpt cliff faces, plateau rims, low-ground rock ridges, and sunken water/lava basins.
    gy = 0
    while gy < gh do
      var gx: Int = 0
      while gx < gw do
        val idx: Int = gy * gw + gx
        val vKind: Byte = kind(idx)
        val crag: Double = signedHash(gx, gy)
        val broad: Double = smoothRidgeNoise(gx.toDouble / Subdivisions, gy.toDouble / Subdivisions)
        if vKind == KindBlocked then
          val topTarget: Double =
            if baseElev(idx) > 0 then baseElev(idx).toDouble * ElevationStepHeight else WallRidgeHeight
          var touchesLower: Boolean = false
          var touchesHighWalkable: Boolean = false
          var minNonBlocked: Double = topTarget

          var dy: Int = -1
          while dy <= 1 do
            val ny: Int = gy + dy
            if ny >= 0 && ny < gh then
              var dx: Int = -1
              while dx <= 1 do
                val nx: Int = gx + dx
                if (dx != 0 || dy != 0) && nx >= 0 && nx < gw then
                  val nIdx: Int = ny * gw + nx
                  val nk: Byte = kind(nIdx)
                  if nk != KindBlocked then
                    val nh: Double = if nk == KindWater then 0.0 else h(nIdx)
                    if nh < minNonBlocked then minNonBlocked = nh
                    if nh < topTarget - LowMargin then touchesLower = true
                    else if nk == KindWalkable && nh >= topTarget - LowMargin then touchesHighWalkable = true
                dx += 1
            dy += 1

          val sculpted: Double =
            if touchesLower && touchesHighWalkable then
              topTarget * SingleTileCliffShare + crag * SingleTileCragAmp
            else if touchesLower then
              val raw: Double = math.max(minNonBlocked + RampWallClearance, topTarget * OuterCliffShare) +
                crag * OuterCragAmp
              math.min(topTarget + OuterTopOvershoot, raw)
            else if touchesHighWalkable then
              topTarget + PlateauRimLift + crag * PlateauRimCragAmp
            else
              topTarget + MesaBaseLift + broad * MesaBroadAmp + crag * MesaCragAmp
          h(idx) = math.max(0.0, sculpted)
        else if vKind == KindWater then
          var distToShore: Int = 3
          var dy: Int = -2
          while dy <= 2 do
            val ny: Int = gy + dy
            if ny >= 0 && ny < gh then
              var dx: Int = -2
              while dx <= 2 do
                val nx: Int = gx + dx
                if nx >= 0 && nx < gw && kind(ny * gw + nx) != KindWater then
                  val cheb: Int = math.max(math.abs(dx), math.abs(dy))
                  if cheb < distToShore then distToShore = cheb
                dx += 1
            dy += 1
          h(idx) =
            if distToShore <= 1 then WaterShallowDepth + crag * WaterBedCragAmp
            else if distToShore == 2 then WaterMidDepth + crag * WaterBedCragAmp
            else WaterDeepDepth + (broad - 0.5) * 0.18
        gx += 1
      gy += 1

    // Step 4: Smooth sunken water beds against shoreline neighbors for curved organic beaches (land stays flat).
    var pass: Int = 0
    while pass < WaterSmoothPasses do
      System.arraycopy(h, 0, nextH, 0, count)
      var wy: Int = 0
      while wy < gh do
        val rowOff: Int = wy * gw
        var wx: Int = 0
        while wx < gw do
          val idx: Int = rowOff + wx
          if kind(idx) == KindWater then
            var sum: Double = h(idx) * 2.0
            var weight: Double = 2.0
            var dy: Int = -1
            while dy <= 1 do
              val ny: Int = wy + dy
              if ny >= 0 && ny < gh then
                var dx: Int = -1
                while dx <= 1 do
                  val nx: Int = wx + dx
                  if (dx != 0 || dy != 0) && nx >= 0 && nx < gw then
                    val nIdx: Int = ny * gw + nx
                    val w: Double = if dx == 0 || dy == 0 then 1.0 else 0.7
                    val nh: Double = if kind(nIdx) == KindWater then h(nIdx) else 0.0
                    sum += nh * w
                    weight += w
                  dx += 1
              dy += 1
            nextH(idx) = math.min(WaterLevel - 0.04, sum / weight)
          wx += 1
        wy += 1
      System.arraycopy(nextH, 0, h, 0, count)
      pass += 1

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

  /** Deterministic signed noise in `[-1.0, 1.0]` for rugged cliff facets. */
  private def signedHash(x: Int, y: Int): Double =
    var n: Int = x * HashMulX + y * HashMulY
    n = (n ^ (n >>> 13)) * HashMixMul
    n = n ^ (n >>> 16)
    ((n & HashMask).toDouble / HashHalfRange) - 1.0
  end signedHash

  /** Smooth multi-tile deterministic noise in `[0.0, 1.0]` for organic canyon ridge heights. */
  private def smoothRidgeNoise(wx: Double, wy: Double): Double =
    val sx: Double = wx * RidgeNoiseFreq
    val sy: Double = wy * RidgeNoiseFreq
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
  end smoothRidgeNoise

end TerrainHeight
