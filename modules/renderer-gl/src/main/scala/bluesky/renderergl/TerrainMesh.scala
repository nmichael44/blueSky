package bluesky.renderergl

import bluesky.core.world.{ StaticMap, TerrainKind, Tile }
import bluesky.ui.TerrainHeight

/** Pure CPU builder for the 3D heightfield terrain mesh plus embedded faceted cliff boulders.
  *
  * Vertex format (`14` floats / `56` bytes per vertex):
  * - `loc 0` (`vec3`): world position `(x, y, z)` in tiles
  * - `loc 1` (`vec3`): unit surface normal `(nx, ny, nz)`
  * - `loc 2` (`vec4`): material weights `(wLowGround, wHighGround, wRamp, wCliff)`
  * - `loc 3` (`vec4`): `(talusProximity, ambientOcclusion, rampDirX, rampDirY)`
  *
  * Triangles use the exact same per-cell diagonal split as `TerrainHeight.heightAt` so rendered ground,
  * units, decals, and ray picking agree everywhere.
  */
final case class TerrainMesh(
  vertices: Array[Float],
  indices: Array[Int],
  terrainVertexCount: Int,
  propVertexCount: Int,
):
  def totalVertexCount: Int = terrainVertexCount + propVertexCount
  def triangleCount: Int = indices.length / 3
end TerrainMesh

object TerrainMesh:
  inline val FloatsPerVertex = 14
  inline val BytesPerVertex = FloatsPerVertex * 4
  val AttribSizes: Vector[Int] = Vector(3, 3, 4, 4)

  private inline val Sub = TerrainHeight.Subdivisions
  private inline val InvSub = 1.0f / Sub
  private inline val RampBoundaryBlend = 0.22f
  private inline val TalusRadiusSub = 3
  private inline val AoMin = 0.44f
  private inline val AoExcessScale = 0.16f
  private inline val RampSlopeThreshold = 0.05f

  // Procedural low-poly boulders & cliffside foliage (strictly inside Blocked cliff/wall tiles)
  private inline val BoulderSpawnChance = 0.38
  private inline val CompanionSpawnChance = 0.55
  private inline val FoliageSpawnChance = 0.34
  private inline val BoulderEmbedDepth = 0.16f
  private inline val BoulderBaseAo = 0.48f
  private inline val BoulderTopAo = 1.0f
  private inline val BoulderMinRadiusXY = 0.28f
  private inline val BoulderMaxRadiusXY = 0.54f
  private inline val BoulderMinRadiusZ = 0.22f
  private inline val BoulderMaxRadiusZ = 0.50f
  private inline val BoulderRoughness = 0.26f
  private inline val CompanionScale = 0.64f
  private inline val PropEdgeMargin = 0.05f
  private inline val PropClampSteps = 8
  private inline val PropKindBoulder = 1.0f
  private inline val PropKindFoliage = 2.0f

  private inline val HashMulX = 374761393
  private inline val HashMulY = 668265263
  private inline val HashMulSeed = 1442695041
  private inline val HashMixMul = 1274126177
  private inline val HashMask = 0x7fffffff
  private inline val HashRange = 2147483647.0

  // Unit subdivided octahedron (32 triangles) for faceted low-poly canyon boulders
  private val RockSphereFaces: Array[(Float, Float, Float)] = buildOctahedronSubdiv1()

  def build(map: StaticMap, terrain: TerrainHeight): TerrainMesh =
    val gw: Int = terrain.gridWidth
    val gh: Int = terrain.gridHeight
    val vCount: Int = gw * gh
    val rawH: IArray[Float] = terrain.rawVertexHeights

    // 1. Build terrain indices using TerrainHeight's exact diagonal split
    val cellCount: Int = (gw - 1) * (gh - 1)
    val terrainIndices: Array[Int] = new Array[Int](cellCount * 6)
    val normalsX: Array[Float] = new Array[Float](vCount)
    val normalsY: Array[Float] = new Array[Float](vCount)
    val normalsZ: Array[Float] = new Array[Float](vCount)

    var idxPos: Int = 0
    var cy: Int = 0
    while cy < gh - 1 do
      var cx: Int = 0
      while cx < gw - 1 do
        val i00: Int = cy * gw + cx
        val i10: Int = i00 + 1
        val i01: Int = i00 + gw
        val i11: Int = i01 + 1

        if terrain.split00To11(cx, cy) then
          terrainIndices(idxPos) = i00
          terrainIndices(idxPos + 1) = i10
          terrainIndices(idxPos + 2) = i11
          terrainIndices(idxPos + 3) = i00
          terrainIndices(idxPos + 4) = i11
          terrainIndices(idxPos + 5) = i01
          accumulateNormal(i00, i10, i11, gw, rawH, normalsX, normalsY, normalsZ)
          accumulateNormal(i00, i11, i01, gw, rawH, normalsX, normalsY, normalsZ)
        else
          terrainIndices(idxPos) = i00
          terrainIndices(idxPos + 1) = i10
          terrainIndices(idxPos + 2) = i01
          terrainIndices(idxPos + 3) = i10
          terrainIndices(idxPos + 4) = i11
          terrainIndices(idxPos + 5) = i01
          accumulateNormal(i00, i10, i01, gw, rawH, normalsX, normalsY, normalsZ)
          accumulateNormal(i10, i11, i01, gw, rawH, normalsX, normalsY, normalsZ)
        idxPos += 6
        cx += 1
      cy += 1

    // 2. Precompute blocked-vertex mask for talus proximity & ramp slope calculation
    val blockedMask: Array[Boolean] = new Array[Boolean](vCount)
    val rampMask: Array[Boolean] = new Array[Boolean](vCount)
    val weights: Array[Float] = new Array[Float](vCount * 4)

    var gy: Int = 0
    while gy < gh do
      val tyMin: Int = if (gy & 1) == 0 then math.max(0, (gy >> 1) - 1) else gy >> 1
      val tyMax: Int = if (gy & 1) == 0 then math.min(map.height - 1, gy >> 1) else gy >> 1
      var gx: Int = 0
      while gx < gw do
        val txMin: Int = if (gx & 1) == 0 then math.max(0, (gx >> 1) - 1) else gx >> 1
        val txMax: Int = if (gx & 1) == 0 then math.min(map.width - 1, gx >> 1) else gx >> 1

        var hasLowWalk: Boolean = false
        var hasHighWalk: Boolean = false
        var hasRamp: Boolean = false
        var hasBlocked: Boolean = false

        var ty: Int = tyMin
        while ty <= tyMax do
          var tx: Int = txMin
          while tx <= txMax do
            val tile: Tile = map.tiles(map.indexOf(tx, ty))
            val tag: Int = tile.terrain.tag
            if tag == TerrainKind.WalkableTag then
              if tile.elevation > 0 then hasHighWalk = true else hasLowWalk = true
            else if tag == TerrainKind.UnbuildableTag then hasRamp = true
            else hasBlocked = true
            tx += 1
          ty += 1

        val vi: Int = gy * gw + gx
        val wOff: Int = vi * 4
        if hasLowWalk || hasHighWalk then
          val walkW: Float = if hasRamp then 1.0f - RampBoundaryBlend else 1.0f
          val rampW: Float = if hasRamp then RampBoundaryBlend else 0.0f
          if hasHighWalk && !hasLowWalk then
            weights(wOff + 1) = walkW
            weights(wOff + 2) = rampW
          else if hasLowWalk && !hasHighWalk then
            weights(wOff) = walkW
            weights(wOff + 2) = rampW
          else
            weights(wOff) = walkW * 0.5f
            weights(wOff + 1) = walkW * 0.5f
            weights(wOff + 2) = rampW
          if hasRamp then rampMask(vi) = true
        else if hasRamp then
          weights(wOff + 2) = 1.0f
          rampMask(vi) = true
        else if hasBlocked then
          weights(wOff + 3) = 1.0f
          blockedMask(vi) = true
        else weights(wOff) = 1.0f
        gx += 1
      gy += 1

    // 3. Populate terrain vertex array with smooth normals, cliff talus proximity, AO, and ramp direction
    val terrainVerts: Array[Float] = new Array[Float](vCount * FloatsPerVertex)
    gy = 0
    while gy < gh do
      var gx: Int = 0
      while gx < gw do
        val vi: Int = gy * gw + gx
        val nxRaw: Float = normalsX(vi)
        val nyRaw: Float = normalsY(vi)
        val nzRaw: Float = normalsZ(vi)
        val nLen: Float = math.sqrt((nxRaw * nxRaw + nyRaw * nyRaw + nzRaw * nzRaw).toDouble).toFloat
        val (nx, ny, nz) =
          if nLen > 1e-6f then (nxRaw / nLen, nyRaw / nLen, nzRaw / nLen) else (0.0f, 0.0f, 1.0f)

        val talus: Float = computeTalusProximity(gx, gy, gw, gh, blockedMask)
        val ao: Float = computeVertexAo(gx, gy, gw, gh, rawH)
        val (rdx, rdy) =
          if rampMask(vi) then computeRampDirection(gx, gy, gw, gh, rawH, blockedMask)
          else (0.0f, 0.0f)

        val vOff: Int = vi * FloatsPerVertex
        val wOff: Int = vi * 4
        terrainVerts(vOff) = gx * InvSub
        terrainVerts(vOff + 1) = gy * InvSub
        terrainVerts(vOff + 2) = rawH(vi)
        terrainVerts(vOff + 3) = nx
        terrainVerts(vOff + 4) = ny
        terrainVerts(vOff + 5) = nz
        terrainVerts(vOff + 6) = weights(wOff)
        terrainVerts(vOff + 7) = weights(wOff + 1)
        terrainVerts(vOff + 8) = weights(wOff + 2)
        terrainVerts(vOff + 9) = weights(wOff + 3)
        terrainVerts(vOff + 10) = talus
        terrainVerts(vOff + 11) = ao
        terrainVerts(vOff + 12) = rdx
        terrainVerts(vOff + 13) = rdy
        gx += 1
      gy += 1

    // 4. Generate deterministic low-poly 3D cliff boulders strictly inside Blocked tiles
    val (propVerts, propIndices, propVertCount) = buildCliffBoulders(map, terrain, vCount)
    val allVerts: Array[Float] = new Array[Float](terrainVerts.length + propVerts.length)
    System.arraycopy(terrainVerts, 0, allVerts, 0, terrainVerts.length)
    System.arraycopy(propVerts, 0, allVerts, terrainVerts.length, propVerts.length)

    val allIndices: Array[Int] = new Array[Int](terrainIndices.length + propIndices.length)
    System.arraycopy(terrainIndices, 0, allIndices, 0, terrainIndices.length)
    System.arraycopy(propIndices, 0, allIndices, terrainIndices.length, propIndices.length)

    TerrainMesh(allVerts, allIndices, vCount, propVertCount)
  end build

  /** Adds triangle `(a, b, c)`'s area-weighted outward (+Z) normal to its three vertices. */
  private def accumulateNormal(
    a: Int,
    b: Int,
    c: Int,
    gw: Int,
    heights: IArray[Float],
    outX: Array[Float],
    outY: Array[Float],
    outZ: Array[Float],
  ): Unit =
    val ax: Float = (a % gw) * InvSub
    val ay: Float = (a / gw) * InvSub
    val az: Float = heights(a)
    val e1x: Float = (b % gw) * InvSub - ax
    val e1y: Float = (b / gw) * InvSub - ay
    val e1z: Float = heights(b) - az
    val e2x: Float = (c % gw) * InvSub - ax
    val e2y: Float = (c / gw) * InvSub - ay
    val e2z: Float = heights(c) - az

    // Cross product e1 x e2 points upward (+Z) in (east, south, up) world coordinates
    val nx: Float = e1y * e2z - e1z * e2y
    val ny: Float = e1z * e2x - e1x * e2z
    val nz: Float = e1x * e2y - e1y * e2x

    outX(a) += nx
    outY(a) += ny
    outZ(a) += nz
    outX(b) += nx
    outY(b) += ny
    outZ(b) += nz
    outX(c) += nx
    outY(c) += ny
    outZ(c) += nz
  end accumulateNormal

  /** Smooth [0..1] cliff-proximity factor driving scree/gravel blending around cliff bases. */
  private def computeTalusProximity(
    gx: Int,
    gy: Int,
    gw: Int,
    gh: Int,
    blockedMask: Array[Boolean],
  ): Float =
    val vi: Int = gy * gw + gx
    if blockedMask(vi) then 1.0f
    else
      val maxDistSq: Int = TalusRadiusSub * TalusRadiusSub
      var bestDistSq: Int = maxDistSq + 1
      var dy: Int = -TalusRadiusSub
      while dy <= TalusRadiusSub do
        val ny: Int = gy + dy
        if ny >= 0 && ny < gh then
          var dx: Int = -TalusRadiusSub
          while dx <= TalusRadiusSub do
            val nx: Int = gx + dx
            if nx >= 0 && nx < gw then
              val d2: Int = dx * dx + dy * dy
              if d2 < bestDistSq && blockedMask(ny * gw + nx) then bestDistSq = d2
            dx += 1
        dy += 1
      if bestDistSq > maxDistSq then 0.0f
      else
        val t: Float = 1.0f - (math.sqrt(bestDistSq.toDouble).toFloat / TalusRadiusSub.toFloat)
        t * t
  end computeTalusProximity

  /** Baked height-difference ambient occlusion darkening concave cliff bases and narrow chokes. */
  private def computeVertexAo(gx: Int, gy: Int, gw: Int, gh: Int, heights: IArray[Float]): Float =
    val selfH: Float = heights(gy * gw + gx)
    var excess: Float = 0.0f
    var dy: Int = -2
    while dy <= 2 do
      val ny: Int = Math.clamp(gy + dy, 0, gh - 1)
      var dx: Int = -2
      while dx <= 2 do
        if dx != 0 || dy != 0 then
          val nx: Int = Math.clamp(gx + dx, 0, gw - 1)
          val diff: Float = heights(ny * gw + nx) - selfH
          if diff > 0.0f then
            val weight: Float = if math.abs(dx) <= 1 && math.abs(dy) <= 1 then 1.0f else 0.45f
            excess += math.min(diff, 1.5f) * weight
        dx += 1
      dy += 1
    Math.clamp(1.0f - excess * AoExcessScale, AoMin, 1.0f)
  end computeVertexAo

  /** Unit 2D uphill slope vector on ramps (zero on flat unbuildable chokes). */
  private def computeRampDirection(
    gx: Int,
    gy: Int,
    gw: Int,
    gh: Int,
    heights: IArray[Float],
    blockedMask: Array[Boolean],
  ): (Float, Float) =
    val vi: Int = gy * gw + gx
    val selfH: Float = heights(vi)
    val hL: Float = if gx > 0 && !blockedMask(vi - 1) then heights(vi - 1) else selfH
    val hR: Float = if gx + 1 < gw && !blockedMask(vi + 1) then heights(vi + 1) else selfH
    val hU: Float = if gy > 0 && !blockedMask(vi - gw) then heights(vi - gw) else selfH
    val hD: Float = if gy + 1 < gh && !blockedMask(vi + gw) then heights(vi + gw) else selfH
    val dx: Float = hR - hL
    val dy: Float = hD - hU
    val len: Float = math.hypot(dx.toDouble, dy.toDouble).toFloat
    if len > RampSlopeThreshold then (dx / len, dy / len) else (0.0f, 0.0f)
  end computeRampDirection

  /** Builds flat-shaded faceted canyon boulders embedded on Blocked cliff/ridge tiles. */
  private def buildCliffBoulders(
    map: StaticMap,
    terrain: TerrainHeight,
    baseVertexOffset: Int,
  ): (Array[Float], Array[Int], Int) =
    val vertBuf = scala.collection.mutable.ArrayBuilder.make[Float]
    val idxBuf = scala.collection.mutable.ArrayBuilder.make[Int]
    var nextVert: Int = baseVertexOffset

    def isBlocked(tx: Int, ty: Int): Boolean =
      map.inBounds(tx, ty) && map.tiles(map.indexOf(tx, ty)).terrain.tag == TerrainKind.BlockedTag
    end isBlocked

    /** True when `(x, y)` lies strictly inside a `Blocked` tile with `PropEdgeMargin` clearance from open tiles. */
    def isSafeBlockedPoint(x: Float, y: Float): Boolean =
      val tx: Int = math.floor(x.toDouble).toInt
      val ty: Int = math.floor(y.toDouble).toInt
      if !isBlocked(tx, ty) then false
      else
        val fx: Float = x - tx.toFloat
        val fy: Float = y - ty.toFloat
        val okW: Boolean = fx >= PropEdgeMargin || isBlocked(tx - 1, ty)
        val okE: Boolean = fx <= 1.0f - PropEdgeMargin || isBlocked(tx + 1, ty)
        val okN: Boolean = fy >= PropEdgeMargin || isBlocked(tx, ty - 1)
        val okS: Boolean = fy <= 1.0f - PropEdgeMargin || isBlocked(tx, ty + 1)
        okW && okE && okN && okS
    end isSafeBlockedPoint

    def clampToBlocked(cx: Float, cy: Float, wx: Float, wy: Float): (Float, Float) =
      if isSafeBlockedPoint(wx, wy) then (wx, wy)
      else
        var lo: Float = 0.0f
        var hi: Float = 1.0f
        var step: Int = 0
        while step < PropClampSteps do
          val mid: Float = (lo + hi) * 0.5f
          if isSafeBlockedPoint(cx + (wx - cx) * mid, cy + (wy - cy) * mid) then lo = mid
          else hi = mid
          step += 1
        (cx + (wx - cx) * lo, cy + (wy - cy) * lo)
    end clampToBlocked

    def isRamp(tx: Int, ty: Int): Boolean =
      map.inBounds(tx, ty) && map.tiles(map.indexOf(tx, ty)).terrain.tag == TerrainKind.UnbuildableTag
    end isRamp

    def addPropMesh(
      cx: Float,
      cy: Float,
      rx: Float,
      ry: Float,
      rz: Float,
      embed: Float,
      roughness: Float,
      propKind: Float,
      tint: Float,
      seed: Int,
    ): Unit =
      if !isSafeBlockedPoint(cx, cy) then return
      val cz: Float = terrain.heightAt(cx.toDouble, cy.toDouble).toFloat - embed
      val yaw: Double = hash01(seed, 17, 1) * math.Pi * 2.0
      val cosY: Float = math.cos(yaw).toFloat
      val sinY: Float = math.sin(yaw).toFloat

      def deform(px: Float, py: Float, pz: Float): (Float, Float, Float) =
        val k: Int = math.round(px * 100.0f) * 31 + math.round(py * 100.0f) * 17 + math.round(pz * 100.0f) * 13
        val jitter: Float = 1.0f + (hash01(seed, k, 2).toFloat * 2.0f - 1.0f) * roughness
        val sx: Float = px * rx * jitter
        val sy: Float = py * ry * jitter
        val sz: Float = pz * rz * jitter
        val rawX: Float = cx + sx * cosY - sy * sinY
        val rawY: Float = cy + sx * sinY + sy * cosY
        val (wx, wy) = clampToBlocked(cx, cy, rawX, rawY)
        val wz: Float = cz + sz
        (wx, wy, wz)
      end deform

      var f: Int = 0
      while f < RockSphereFaces.length do
        val (a0, a1, a2) = RockSphereFaces(f)
        val (b0, b1, b2) = RockSphereFaces(f + 1)
        val (c0, c1, c2) = RockSphereFaces(f + 2)
        val (ax, ay, az) = deform(a0, a1, a2)
        val (bx, by, bz) = deform(b0, b1, b2)
        val (cxp, cyp, czp) = deform(c0, c1, c2)

        val e1x: Float = bx - ax
        val e1y: Float = by - ay
        val e1z: Float = bz - az
        val e2x: Float = cxp - ax
        val e2y: Float = cyp - ay
        val e2z: Float = czp - az
        var fnx: Float = e1y * e2z - e1z * e2y
        var fny: Float = e1z * e2x - e1x * e2z
        var fnz: Float = e1x * e2y - e1y * e2x
        val midX: Float = (ax + bx + cxp) * (1.0f / 3.0f) - cx
        val midY: Float = (ay + by + cyp) * (1.0f / 3.0f) - cy
        val midZ: Float = (az + bz + czp) * (1.0f / 3.0f) - cz
        if fnx * midX + fny * midY + fnz * midZ < 0.0f then
          fnx = -fnx
          fny = -fny
          fnz = -fnz
        val nLen: Float = math.sqrt((fnx * fnx + fny * fny + fnz * fnz).toDouble).toFloat
        if nLen > 1e-6f then
          fnx /= nLen
          fny /= nLen
          fnz /= nLen

        def pushVertex(vx: Float, vy: Float, vz: Float): Unit =
          val relZ: Float = Math.clamp((vz - cz) / math.max(0.1f, rz) * 0.5f + 0.5f, 0.0f, 1.0f)
          val ao: Float = BoulderBaseAo + (BoulderTopAo - BoulderBaseAo) * relZ
          vertBuf += vx += vy += vz
          vertBuf += fnx += fny += fnz
          vertBuf += 0.0f += 0.0f += 0.0f += 1.0f
          vertBuf += 0.85f += ao += propKind += tint
        end pushVertex

        pushVertex(ax, ay, az)
        pushVertex(bx, by, bz)
        pushVertex(cxp, cyp, czp)
        idxBuf += nextVert += (nextVert + 1) += (nextVert + 2)
        nextVert += 3
        f += 3
    end addPropMesh

    var ty: Int = 0
    while ty < map.height do
      var tx: Int = 0
      while tx < map.width do
        if isBlocked(tx, ty) then
          val blockedNeighbors: Int =
            (if isBlocked(tx - 1, ty) then 1 else 0) +
              (if isBlocked(tx + 1, ty) then 1 else 0) +
              (if isBlocked(tx, ty - 1) then 1 else 0) +
              (if isBlocked(tx, ty + 1) then 1 else 0)
          val nearRamp: Boolean =
            isRamp(tx - 1, ty) || isRamp(tx + 1, ty) || isRamp(tx, ty - 1) || isRamp(tx, ty + 1)

          if blockedNeighbors >= 2 && !nearRamp then
            val blkW: Boolean = isBlocked(tx - 1, ty)
            val blkE: Boolean = isBlocked(tx + 1, ty)
            val blkN: Boolean = isBlocked(tx, ty - 1)
            val blkS: Boolean = isBlocked(tx, ty + 1)
            val seed: Int = tx * 73856093 ^ ty * 19349663
            // Shift center gently away from open walkable edges so boulders sit naturally inside the cliff
            val biasX: Float = (if blkE then 0.10f else 0.0f) - (if blkW then 0.10f else 0.0f)
            val biasY: Float = (if blkS then 0.10f else 0.0f) - (if blkN then 0.10f else 0.0f)
            val ox: Float = (hash01(tx, ty, 3).toFloat - 0.5f) * 0.24f + biasX
            val oy: Float = (hash01(tx, ty, 4).toFloat - 0.5f) * 0.24f + biasY
            val cx: Float = Math.clamp(tx.toFloat + 0.5f + ox, tx.toFloat + 0.22f, tx.toFloat + 0.78f)
            val cy: Float = Math.clamp(ty.toFloat + 0.5f + oy, ty.toFloat + 0.22f, ty.toFloat + 0.78f)
            val clearW: Float = if blkW then Float.MaxValue else cx - (tx.toFloat + PropEdgeMargin)
            val clearE: Float = if blkE then Float.MaxValue else (tx.toFloat + 1.0f - PropEdgeMargin) - cx
            val clearN: Float = if blkN then Float.MaxValue else cy - (ty.toFloat + PropEdgeMargin)
            val clearS: Float = if blkS then Float.MaxValue else (ty.toFloat + 1.0f - PropEdgeMargin) - cy
            val minClear: Float = math.min(math.min(clearW, clearE), math.min(clearN, clearS))

            if hash01(tx, ty, 0) < BoulderSpawnChance then
              val maxR: Float = minClear / (1.0f + BoulderRoughness)
              val rawRx: Float =
                BoulderMinRadiusXY + hash01(tx, ty, 5).toFloat * (BoulderMaxRadiusXY - BoulderMinRadiusXY)
              val rawRy: Float =
                BoulderMinRadiusXY + hash01(tx, ty, 6).toFloat * (BoulderMaxRadiusXY - BoulderMinRadiusXY)
              val fitScale: Float = math.min(1.0f, maxR / math.max(rawRx, rawRy))
              val rx: Float = rawRx * fitScale
              val ry: Float = rawRy * fitScale
              val rz: Float =
                (BoulderMinRadiusZ + hash01(tx, ty, 7).toFloat * (BoulderMaxRadiusZ - BoulderMinRadiusZ)) *
                  math.max(0.75f, fitScale)
              val rockTint: Float = hash01(tx, ty, 10).toFloat * 2.0f - 1.0f
              addPropMesh(cx, cy, rx, ry, rz, BoulderEmbedDepth, BoulderRoughness, PropKindBoulder, rockTint, seed)

              if blockedNeighbors >= 3 && hash01(tx, ty, 8) < CompanionSpawnChance then
                val ang: Double = hash01(tx, ty, 9) * math.Pi * 2.0
                val dist: Float = 0.26f
                val subTint: Float = hash01(tx, ty, 11).toFloat * 2.0f - 1.0f
                val (subX, subY) = clampToBlocked(
                  cx,
                  cy,
                  cx + math.cos(ang).toFloat * dist,
                  cy + math.sin(ang).toFloat * dist,
                )
                addPropMesh(
                  subX,
                  subY,
                  rx * CompanionScale,
                  ry * CompanionScale,
                  rz * CompanionScale,
                  BoulderEmbedDepth * 0.8f,
                  BoulderRoughness,
                  PropKindBoulder,
                  subTint,
                  seed ^ 0x5a5a,
                )
            else if hash01(tx, ty, 12) < FoliageSpawnChance then
              // Stylized low-poly frontier scrub tuft nestled on cliff tops and canyon ridges
              val maxFoliageR: Float = minClear / 1.30f
              val r: Float = math.min(maxFoliageR, 0.24f + hash01(tx, ty, 13).toFloat * 0.18f)
              val h: Float = 0.18f + hash01(tx, ty, 14).toFloat * 0.16f
              val leafTint: Float = hash01(tx, ty, 15).toFloat * 2.0f - 1.0f
              addPropMesh(cx, cy, r, r * 0.92f, h, 0.06f, 0.30f, PropKindFoliage, leafTint, seed ^ 0x3c3c)
              val ang: Double = hash01(tx, ty, 16) * math.Pi * 2.0
              val (subX, subY) = clampToBlocked(
                cx,
                cy,
                cx + math.cos(ang).toFloat * r * 0.60f,
                cy + math.sin(ang).toFloat * r * 0.60f,
              )
              addPropMesh(
                subX,
                subY,
                r * 0.72f,
                r * 0.68f,
                h * 0.78f,
                0.05f,
                0.30f,
                PropKindFoliage,
                -leafTint * 0.5f,
                seed ^ 0x7171,
              )
        tx += 1
      ty += 1

    (vertBuf.result(), idxBuf.result(), nextVert - baseVertexOffset)
  end buildCliffBoulders

  /** Builds a 32-triangle unit icosa-like subdivided octahedron as flat triangle triples. */
  private def buildOctahedronSubdiv1(): Array[(Float, Float, Float)] =
    val top: (Float, Float, Float) = (0.0f, 0.0f, 1.0f)
    val bot: (Float, Float, Float) = (0.0f, 0.0f, -1.0f)
    val e: (Float, Float, Float) = (1.0f, 0.0f, 0.0f)
    val w: (Float, Float, Float) = (-1.0f, 0.0f, 0.0f)
    val s: (Float, Float, Float) = (0.0f, 1.0f, 0.0f)
    val n: (Float, Float, Float) = (0.0f, -1.0f, 0.0f)
    val baseFaces: Vector[((Float, Float, Float), (Float, Float, Float), (Float, Float, Float))] = Vector(
      (top, e, s),
      (top, s, w),
      (top, w, n),
      (top, n, e),
      (bot, s, e),
      (bot, w, s),
      (bot, n, w),
      (bot, e, n),
    )

    def mid(a: (Float, Float, Float), b: (Float, Float, Float)): (Float, Float, Float) =
      val x: Float = a._1 + b._1
      val y: Float = a._2 + b._2
      val z: Float = a._3 + b._3
      val inv: Float = 1.0f / math.sqrt((x * x + y * y + z * z).toDouble).toFloat
      (x * inv, y * inv, z * inv)
    end mid

    val out = Array.newBuilder[(Float, Float, Float)]
    baseFaces.foreach: (a, b, c) =>
      val ab: (Float, Float, Float) = mid(a, b)
      val bc: (Float, Float, Float) = mid(b, c)
      val ca: (Float, Float, Float) = mid(c, a)
      out += a += ab += ca
      out += ab += b += bc
      out += ca += bc += c
      out += ab += bc += ca
    out.result()
  end buildOctahedronSubdiv1

  private def hash01(x: Int, y: Int, seed: Int): Double =
    var n: Int = x * HashMulX + y * HashMulY + seed * HashMulSeed
    n = (n ^ (n >>> 13)) * HashMixMul
    n = n ^ (n >>> 16)
    (n & HashMask).toDouble / HashRange
  end hash01

end TerrainMesh
