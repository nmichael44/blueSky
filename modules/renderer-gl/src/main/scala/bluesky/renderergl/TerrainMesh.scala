package bluesky.renderergl

import bluesky.core.scenario.{ LandmarkKind, MapLandmark, MapTheme }
import bluesky.core.world.{ StaticMap, TerrainKind, Tile }
import bluesky.ui.TerrainHeight
import scala.annotation.switch

/** Pure CPU builder for the 3D heightfield terrain mesh plus embedded cliff boulders, 3D forest groves, rock spires,
  * and decorative scenic landmarks.
  *
  * Vertex format (`14` floats / `56` bytes per vertex):
  * - `loc 0` (`vec3`): world position `(x, y, z)` in tiles
  * - `loc 1` (`vec3`): unit surface normal `(nx, ny, nz)`
  * - `loc 2` (`vec4`): material weights `(wLowGround, wHighGround, wRamp, wCliff)`
  * - `loc 3` (`vec4`):
  *   - Terrain vertices: `(talusProximity, ao, shoreProximity, citadelMask)`
  *   - 3D prop vertices (`wCliff == 1 && aMeta.z >= 1`): `(0.85, ao, propKind, propTint)`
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
  private inline val ShoreRadiusSub = 4
  private inline val CitadelRadiusTiles = 27.0
  private inline val AoMin = 0.44f
  private inline val AoExcessScale = 0.16f

  // Prop geometry constants (all strictly inside solid non-water Blocked tiles)
  private inline val PropEdgeMargin = 0.05f
  private inline val PropClampSteps = 8
  private inline val BoulderEmbedDepth = 0.16f
  private inline val BoulderBaseAo = 0.48f
  private inline val BoulderTopAo = 1.0f
  private inline val BoulderMinRadiusXY = 0.28f
  private inline val BoulderMaxRadiusXY = 0.52f
  private inline val BoulderMinRadiusZ = 0.22f
  private inline val BoulderMaxRadiusZ = 0.48f
  private inline val BoulderRoughness = 0.26f
  private inline val CompanionScale = 0.64f

  // Prop kind tags encoded in aMeta.z when aWeights.w == 1
  private inline val PropKindBoulder = 1.0f
  private inline val PropKindSpire = 2.0f
  private inline val PropKindTrunk = 3.0f
  private inline val PropKindCanopy = 4.0f
  private inline val PropKindLandmark = 5.0f

  private inline val HashMulX = 374761393
  private inline val HashMulY = 668265263
  private inline val HashMulSeed = 1442695041
  private inline val HashMixMul = 1274126177
  private inline val HashMask = 0x7fffffff
  private inline val HashRange = 2147483647.0

  // Unit subdivided octahedron (32 triangles) for faceted low-poly boulders & broadleaf crowns
  private val RockSphereFaces: Array[(Float, Float, Float)] = buildOctahedronSubdiv1()

  def build(
    map: StaticMap,
    terrain: TerrainHeight,
    theme: MapTheme = MapTheme.FrontierCanyon,
    mainBasePositions: Vector[(Double, Double)] = Vector.empty,
    landmarks: Vector[MapLandmark] = Vector.empty,
  ): TerrainMesh =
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

    // 2. Precompute solid-cliff and water masks + material weights
    val solidCliffMask: Array[Boolean] = new Array[Boolean](vCount)
    val waterMask: Array[Boolean] = new Array[Boolean](vCount)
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
        var hasSolidCliff: Boolean = false
        var hasWater: Boolean = false

        var ty: Int = tyMin
        while ty <= tyMax do
          var tx: Int = txMin
          while tx <= txMax do
            val tile: Tile = map.tiles(map.indexOf(tx, ty))
            if tile.isWater then hasWater = true
            else
              val tag: Int = tile.terrain.tag
              if tag == TerrainKind.WalkableTag then
                if tile.elevation > 0 then hasHighWalk = true else hasLowWalk = true
              else if tag == TerrainKind.UnbuildableTag then hasRamp = true
              else hasSolidCliff = true
            tx += 1
          ty += 1

        val vi: Int = gy * gw + gx
        val wOff: Int = vi * 4
        if hasWater then waterMask(vi) = true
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
        else if hasRamp then weights(wOff + 2) = 1.0f
        else if hasSolidCliff then
          weights(wOff + 3) = 1.0f
          solidCliffMask(vi) = true
        else
          // Pure water seabed vertex uses low-ground weight (shader reads z < -0.02 + shoreProximity)
          weights(wOff) = 1.0f
        gx += 1
      gy += 1

    // 3. Populate terrain vertex array
    val hasCitadels: Boolean = theme.tag != MapTheme.FrontierCanyonTag && mainBasePositions.nonEmpty
    val citadelRadiusSq: Double = CitadelRadiusTiles * CitadelRadiusTiles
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

        val wx: Float = gx * InvSub
        val wy: Float = gy * InvSub
        val talus: Float = computeProximity(gx, gy, gw, gh, solidCliffMask, TalusRadiusSub)
        val ao: Float = computeVertexAo(gx, gy, gw, gh, rawH)
        val shore: Float =
          if map.hasWater && !solidCliffMask(vi) then computeProximity(gx, gy, gw, gh, waterMask, ShoreRadiusSub)
          else 0.0f
        val citadel: Float =
          if hasCitadels && (weights(vi * 4 + 1) > 0.25f || (weights(vi * 4 + 2) > 0.0f && rawH(vi) > 0.5f)) &&
            mainBasePositions.exists((bx, by) =>
              val ddx: Double = wx.toDouble - bx
              val ddy: Double = wy.toDouble - by
              ddx * ddx + ddy * ddy <= citadelRadiusSq
            )
          then 1.0f
          else 0.0f

        val vOff: Int = vi * FloatsPerVertex
        val wOff: Int = vi * 4
        terrainVerts(vOff) = wx
        terrainVerts(vOff + 1) = wy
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
        terrainVerts(vOff + 12) = shore
        terrainVerts(vOff + 13) = citadel
        gx += 1
      gy += 1

    // 4. Generate deterministic 3D cliff boulders, rock spires, forest groves, and landmarks on solid Blocked tiles
    val (propVerts, propIndices, propVertCount) = buildCliffProps(map, terrain, theme, landmarks, vCount)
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

  /** Smooth [0..1] squared distance falloff to nearest `true` vertex in `mask` within `radiusSub` sub-cells. */
  private def computeProximity(
    gx: Int,
    gy: Int,
    gw: Int,
    gh: Int,
    mask: Array[Boolean],
    radiusSub: Int,
  ): Float =
    val vi: Int = gy * gw + gx
    if mask(vi) then 1.0f
    else
      val maxDistSq: Int = radiusSub * radiusSub
      var bestDistSq: Int = maxDistSq + 1
      var dy: Int = -radiusSub
      while dy <= radiusSub do
        val ny: Int = gy + dy
        if ny >= 0 && ny < gh then
          var dx: Int = -radiusSub
          while dx <= radiusSub do
            val nx: Int = gx + dx
            if nx >= 0 && nx < gw then
              val d2: Int = dx * dx + dy * dy
              if d2 < bestDistSq && mask(ny * gw + nx) then bestDistSq = d2
            dx += 1
        dy += 1
      if bestDistSq > maxDistSq then 0.0f
      else
        val t: Float = 1.0f - (math.sqrt(bestDistSq.toDouble).toFloat / radiusSub.toFloat)
        t * t
  end computeProximity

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

  /** Builds theme-appropriate 3D boulders, spires, forest groves, and landmarks strictly on solid Blocked tiles. */
  private def buildCliffProps(
    map: StaticMap,
    terrain: TerrainHeight,
    theme: MapTheme,
    landmarks: Vector[MapLandmark],
    baseVertexOffset: Int,
  ): (Array[Float], Array[Int], Int) =
    val vertBuf = scala.collection.mutable.ArrayBuilder.make[Float]
    val idxBuf = scala.collection.mutable.ArrayBuilder.make[Int]
    var nextVert: Int = baseVertexOffset

    def isSolidBlocked(tx: Int, ty: Int): Boolean =
      if !map.inBounds(tx, ty) then false
      else
        val tile: Tile = map.tiles(map.indexOf(tx, ty))
        tile.terrain.tag == TerrainKind.BlockedTag && !tile.isWater
    end isSolidBlocked

    /** True when `(x, y)` lies strictly inside a solid non-water `Blocked` tile with `PropEdgeMargin` clearance. */
    def isSafeBlockedPoint(x: Float, y: Float): Boolean =
      val tx: Int = math.floor(x.toDouble).toInt
      val ty: Int = math.floor(y.toDouble).toInt
      if !isSolidBlocked(tx, ty) then false
      else
        val fx: Float = x - tx.toFloat
        val fy: Float = y - ty.toFloat
        val okW: Boolean = fx >= PropEdgeMargin || isSolidBlocked(tx - 1, ty)
        val okE: Boolean = fx <= 1.0f - PropEdgeMargin || isSolidBlocked(tx + 1, ty)
        val okN: Boolean = fy >= PropEdgeMargin || isSolidBlocked(tx, ty - 1)
        val okS: Boolean = fy <= 1.0f - PropEdgeMargin || isSolidBlocked(tx, ty + 1)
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

    def pushTri(
      ax: Float,
      ay: Float,
      az: Float,
      bx: Float,
      by: Float,
      bz: Float,
      cxp: Float,
      cyp: Float,
      czp: Float,
      refX: Float,
      refY: Float,
      refZ: Float,
      aoA: Float,
      aoB: Float,
      aoC: Float,
      propKind: Float,
      tint: Float,
    ): Unit =
      val e1x: Float = bx - ax
      val e1y: Float = by - ay
      val e1z: Float = bz - az
      val e2x: Float = cxp - ax
      val e2y: Float = cyp - ay
      val e2z: Float = czp - az
      var fnx: Float = e1y * e2z - e1z * e2y
      var fny: Float = e1z * e2x - e1x * e2z
      var fnz: Float = e1x * e2y - e1y * e2x
      val midX: Float = (ax + bx + cxp) * (1.0f / 3.0f) - refX
      val midY: Float = (ay + by + cyp) * (1.0f / 3.0f) - refY
      val midZ: Float = (az + bz + czp) * (1.0f / 3.0f) - refZ
      if fnx * midX + fny * midY + fnz * midZ < 0.0f then
        fnx = -fnx
        fny = -fny
        fnz = -fnz
      val nLen: Float = math.sqrt((fnx * fnx + fny * fny + fnz * fnz).toDouble).toFloat
      if nLen > 1e-6f then
        fnx /= nLen
        fny /= nLen
        fnz /= nLen

        def emitV(vx: Float, vy: Float, vz: Float, ao: Float): Unit =
          vertBuf += vx += vy += vz += fnx += fny += fnz
          vertBuf += 0.0f += 0.0f += 0.0f += 1.0f += 0.85f += ao += propKind += tint
        end emitV
        emitV(ax, ay, az, aoA)
        emitV(bx, by, bz, aoB)
        emitV(cxp, cyp, czp, aoC)
        idxBuf += nextVert += (nextVert + 1) += (nextVert + 2)
        nextVert += 3
    end pushTri

    /** Adds a faceted ellipsoid (boulder or broadleaf canopy puff) centered at `(cx, cy, baseZ)`. */
    def addBlob(
      cx: Float,
      cy: Float,
      baseZ: Float,
      rx: Float,
      ry: Float,
      rz: Float,
      roughness: Float,
      propKind: Float,
      tint: Float,
      seed: Int,
    ): Unit =
      if !isSafeBlockedPoint(cx, cy) then return
      val yaw: Double = hash01(seed, 17, 1) * math.Pi * 2.0
      val cosY: Float = math.cos(yaw).toFloat
      val sinY: Float = math.sin(yaw).toFloat

      def deform(px: Float, py: Float, pz: Float): (Float, Float, Float) =
        val k: Int = math.round(px * 100.0f) * 31 + math.round(py * 100.0f) * 17 + math.round(pz * 100.0f) * 13
        val jitter: Float = 1.0f + (hash01(seed, k, 2).toFloat * 2.0f - 1.0f) * roughness
        val sx: Float = px * rx * jitter
        val sy: Float = py * ry * jitter
        val sz: Float = pz * rz * jitter
        val (wx, wy) = clampToBlocked(cx, cy, cx + sx * cosY - sy * sinY, cy + sx * sinY + sy * cosY)
        (wx, wy, baseZ + sz)
      end deform

      def vertAo(vz: Float): Float =
        val relZ: Float = Math.clamp((vz - baseZ) / math.max(0.1f, rz) * 0.5f + 0.5f, 0.0f, 1.0f)
        BoulderBaseAo + (BoulderTopAo - BoulderBaseAo) * relZ
      end vertAo

      var f: Int = 0
      while f < RockSphereFaces.length do
        val (a0, a1, a2) = RockSphereFaces(f)
        val (b0, b1, b2) = RockSphereFaces(f + 1)
        val (c0, c1, c2) = RockSphereFaces(f + 2)
        val (ax, ay, az) = deform(a0, a1, a2)
        val (bx, by, bz) = deform(b0, b1, b2)
        val (cxp, cyp, czp) = deform(c0, c1, c2)
        pushTri(
          ax,
          ay,
          az,
          bx,
          by,
          bz,
          cxp,
          cyp,
          czp,
          cx,
          cy,
          baseZ,
          vertAo(az),
          vertAo(bz),
          vertAo(czp),
          propKind,
          tint,
        )
        f += 3
    end addBlob

    /** Adds a tapered faceted N-sided cone/frustum (tree tier, trunk, or jagged rock spire). */
    def addConeFrustum(
      cx: Float,
      cy: Float,
      zBot: Float,
      zTop: Float,
      rBot: Float,
      rTop: Float,
      sides: Int,
      roughness: Float,
      propKind: Float,
      tint: Float,
      seed: Int,
    ): Unit =
      if !isSafeBlockedPoint(cx, cy) then return
      val yaw0: Double = hash01(seed, 5, 1) * math.Pi * 2.0
      val refZ: Float = (zBot + zTop) * 0.5f
      val bxArr: Array[Float] = new Array[Float](sides)
      val byArr: Array[Float] = new Array[Float](sides)
      val txArr: Array[Float] = new Array[Float](sides)
      val tyArr: Array[Float] = new Array[Float](sides)
      var i: Int = 0
      while i < sides do
        val ang: Double = yaw0 + (math.Pi * 2.0 * i.toDouble / sides.toDouble)
        val jb: Float = 1.0f + (hash01(seed, i, 3).toFloat * 2.0f - 1.0f) * roughness
        val jt: Float = 1.0f + (hash01(seed, i, 4).toFloat * 2.0f - 1.0f) * roughness
        val cosA: Float = math.cos(ang).toFloat
        val sinA: Float = math.sin(ang).toFloat
        val (bx, by) = clampToBlocked(cx, cy, cx + cosA * rBot * jb, cy + sinA * rBot * jb)
        val (tx, ty) = clampToBlocked(cx, cy, cx + cosA * rTop * jt, cy + sinA * rTop * jt)
        bxArr(i) = bx
        byArr(i) = by
        txArr(i) = tx
        tyArr(i) = ty
        i += 1

      val tipOffX: Float = (hash01(seed, 9, 5).toFloat - 0.5f) * rBot * roughness * 0.6f
      val tipOffY: Float = (hash01(seed, 10, 5).toFloat - 0.5f) * rBot * roughness * 0.6f
      val (apexX, apexY) = clampToBlocked(cx, cy, cx + tipOffX, cy + tipOffY)

      i = 0
      while i < sides do
        val j: Int = (i + 1) % sides
        if rTop <= 0.02f then
          pushTri(
            bxArr(i),
            byArr(i),
            zBot,
            bxArr(j),
            byArr(j),
            zBot,
            apexX,
            apexY,
            zTop,
            cx,
            cy,
            refZ,
            0.55f,
            0.55f,
            1.0f,
            propKind,
            tint,
          )
        else
          pushTri(
            bxArr(i),
            byArr(i),
            zBot,
            bxArr(j),
            byArr(j),
            zBot,
            txArr(j),
            tyArr(j),
            zTop,
            cx,
            cy,
            refZ,
            0.58f,
            0.58f,
            0.96f,
            propKind,
            tint,
          )
          pushTri(
            bxArr(i),
            byArr(i),
            zBot,
            txArr(j),
            tyArr(j),
            zTop,
            txArr(i),
            tyArr(i),
            zTop,
            cx,
            cy,
            refZ,
            0.58f,
            0.96f,
            0.96f,
            propKind,
            tint,
          )
          pushTri(
            txArr(i),
            tyArr(i),
            zTop,
            txArr(j),
            tyArr(j),
            zTop,
            apexX,
            apexY,
            zTop + 0.04f,
            cx,
            cy,
            zBot,
            0.96f,
            0.96f,
            1.0f,
            propKind,
            tint,
          )
        i += 1
    end addConeFrustum

    /** Tall multi-tiered stylized conifer/pine tree (`height ~ 1.7..2.7` tiles). */
    def addConiferTree(cx: Float, cy: Float, maxR: Float, scale: Float, tint: Float, seed: Int): Unit =
      val gz: Float = terrain.heightAt(cx.toDouble, cy.toDouble).toFloat - 0.10f
      val rBase: Float = math.min(maxR, 0.58f * scale)
      val trunkH: Float = 0.55f * scale
      val trunkR: Float = math.min(rBase * 0.24f, 0.13f * scale)
      addConeFrustum(cx, cy, gz, gz + trunkH + 0.25f, trunkR, trunkR * 0.55f, 6, 0.08f, PropKindTrunk, tint, seed)
      // 3 stacked jagged evergreen tiers tapering sharply to a crown
      addConeFrustum(
        cx,
        cy,
        gz + trunkH * 0.72f,
        gz + trunkH + 1.05f * scale,
        rBase,
        0.0f,
        7,
        0.22f,
        PropKindCanopy,
        tint,
        seed ^ 0x11,
      )
      addConeFrustum(
        cx,
        cy,
        gz + trunkH + 0.50f * scale,
        gz + trunkH + 1.65f * scale,
        rBase * 0.78f,
        0.0f,
        7,
        0.22f,
        PropKindCanopy,
        tint + 0.15f,
        seed ^ 0x22,
      )
      addConeFrustum(
        cx,
        cy,
        gz + trunkH + 1.12f * scale,
        gz + trunkH + 2.15f * scale,
        rBase * 0.52f,
        0.0f,
        6,
        0.18f,
        PropKindCanopy,
        tint + 0.30f,
        seed ^ 0x33,
      )
    end addConiferTree

    /** Lush clustered broadleaf/tropical tree (`height ~ 1.5..2.3` tiles). */
    def addBroadleafTree(cx: Float, cy: Float, maxR: Float, scale: Float, tint: Float, seed: Int): Unit =
      val gz: Float = terrain.heightAt(cx.toDouble, cy.toDouble).toFloat - 0.10f
      val rCrown: Float = math.min(maxR * 0.85f, 0.56f * scale)
      val trunkH: Float = 0.70f * scale
      val trunkR: Float = math.min(rCrown * 0.25f, 0.14f * scale)
      addConeFrustum(cx, cy, gz, gz + trunkH + 0.2f, trunkR, trunkR * 0.6f, 6, 0.10f, PropKindTrunk, tint, seed)
      // Central canopy + 2 offset lush crown puffs
      addBlob(
        cx,
        cy,
        gz + trunkH + 0.52f * scale,
        rCrown,
        rCrown * 0.94f,
        0.52f * scale,
        0.24f,
        PropKindCanopy,
        tint,
        seed,
      )
      val a1: Double = hash01(seed, 3, 7) * math.Pi * 2.0
      val (p1x, p1y) =
        clampToBlocked(cx, cy, cx + math.cos(a1).toFloat * rCrown * 0.45f, cy + math.sin(a1).toFloat * rCrown * 0.45f)
      addBlob(
        p1x,
        p1y,
        gz + trunkH + 0.36f * scale,
        rCrown * 0.72f,
        rCrown * 0.68f,
        0.40f * scale,
        0.24f,
        PropKindCanopy,
        tint - 0.2f,
        seed ^ 0x44,
      )
      val a2: Double = a1 + 2.3
      val (p2x, p2y) =
        clampToBlocked(cx, cy, cx + math.cos(a2).toFloat * rCrown * 0.42f, cy + math.sin(a2).toFloat * rCrown * 0.42f)
      addBlob(
        p2x,
        p2y,
        gz + trunkH + 0.72f * scale,
        rCrown * 0.65f,
        rCrown * 0.62f,
        0.38f * scale,
        0.22f,
        PropKindCanopy,
        tint + 0.25f,
        seed ^ 0x55,
      )
    end addBroadleafTree

    /** Tall jagged canyon/volcanic rock spire (`height ~ 1.2..2.2` tiles). */
    def addRockSpire(cx: Float, cy: Float, maxR: Float, scale: Float, tint: Float, seed: Int): Unit =
      val gz: Float = terrain.heightAt(cx.toDouble, cy.toDouble).toFloat - 0.18f
      val rBase: Float = math.min(maxR, 0.54f * scale)
      val hMid: Float = 0.95f * scale
      val hTop: Float = 1.85f * scale
      addConeFrustum(cx, cy, gz, gz + hMid, rBase, rBase * 0.58f, 6, 0.28f, PropKindSpire, tint, seed)
      addConeFrustum(
        cx,
        cy,
        gz + hMid - 0.05f,
        gz + hTop,
        rBase * 0.56f,
        0.0f,
        6,
        0.26f,
        PropKindSpire,
        tint,
        seed ^ 0x66,
      )
    end addRockSpire

    /** Adds scenic landmarks (`OutpostDome`, `Monolith`, `WatchBeacon`) on their designated Blocked islands. */
    landmarks.foreach: lm =>
      val cx: Float = lm.tile.x.toFloat + 0.5f
      val cy: Float = lm.tile.y.toFloat + 0.5f
      if isSafeBlockedPoint(cx, cy) then
        val gz: Float = terrain.heightAt(cx.toDouble, cy.toDouble).toFloat - 0.12f
        val seed: Int = lm.tile.x * 19349663 ^ lm.tile.y * 83492791
        (lm.kind.tag: @switch) match
          case LandmarkKind.OutpostDomeTag =>
            // Octagonal stone plinth + glowing blue geodesic dome (like the SC2 archipelago corners!)
            addConeFrustum(cx, cy, gz, gz + 0.36f, 1.35f, 1.22f, 8, 0.0f, PropKindLandmark, 0.0f, seed)
            addBlob(cx, cy, gz + 0.34f, 1.05f, 1.05f, 1.12f, 0.04f, PropKindLandmark, 1.0f, seed ^ 1)
            addConeFrustum(cx, cy, gz + 1.32f, gz + 1.72f, 0.22f, 0.05f, 6, 0.0f, PropKindLandmark, 0.0f, seed ^ 2)
          case LandmarkKind.MonolithTag =>
            // Stepped basalt plinth + towering obsidian obelisk with glowing core band
            addConeFrustum(cx, cy, gz, gz + 0.32f, 1.05f, 0.85f, 6, 0.06f, PropKindLandmark, 0.0f, seed)
            addConeFrustum(cx, cy, gz + 0.28f, gz + 1.55f, 0.56f, 0.42f, 4, 0.05f, PropKindLandmark, 0.0f, seed ^ 1)
            addConeFrustum(cx, cy, gz + 1.50f, gz + 1.88f, 0.44f, 0.38f, 4, 0.0f, PropKindLandmark, 2.0f, seed ^ 2)
            addConeFrustum(cx, cy, gz + 1.85f, gz + 2.75f, 0.38f, 0.0f, 4, 0.05f, PropKindLandmark, 0.0f, seed ^ 3)
          case LandmarkKind.WatchBeaconTag =>
            // Armored base + slender tall comms spire + glowing cyan beacon prism
            addConeFrustum(cx, cy, gz, gz + 0.42f, 0.92f, 0.68f, 6, 0.0f, PropKindLandmark, 0.0f, seed)
            addConeFrustum(cx, cy, gz + 0.38f, gz + 2.15f, 0.30f, 0.14f, 6, 0.0f, PropKindLandmark, 0.0f, seed ^ 1)
            addBlob(cx, cy, gz + 2.28f, 0.26f, 0.26f, 0.34f, 0.0f, PropKindLandmark, 3.0f, seed ^ 2)
          case other =>
            throw IllegalStateException(s"Unhandled LandmarkKind tag: $other")

    // Keep natural scatter clear of landmark footprints
    def nearLandmark(tx: Int, ty: Int): Boolean =
      landmarks.exists(lm => math.abs(tx - lm.tile.x) <= 2 && math.abs(ty - lm.tile.y) <= 2)
    end nearLandmark

    var ty: Int = 0
    while ty < map.height do
      var tx: Int = 0
      while tx < map.width do
        if isSolidBlocked(tx, ty) && !nearLandmark(tx, ty) then
          val blkW: Boolean = isSolidBlocked(tx - 1, ty)
          val blkE: Boolean = isSolidBlocked(tx + 1, ty)
          val blkN: Boolean = isSolidBlocked(tx, ty - 1)
          val blkS: Boolean = isSolidBlocked(tx, ty + 1)
          val blockedNeighbors: Int =
            (if blkW then 1 else 0) + (if blkE then 1 else 0) + (if blkN then 1 else 0) + (if blkS then 1 else 0)
          val nearRamp: Boolean =
            isRamp(tx - 1, ty) || isRamp(tx + 1, ty) || isRamp(tx, ty - 1) || isRamp(tx, ty + 1)

          if blockedNeighbors >= 2 && !nearRamp then
            val seed: Int = tx * 73856093 ^ ty * 19349663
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
            val roll: Double = hash01(tx, ty, 0)
            val tint: Float = hash01(tx, ty, 10).toFloat * 2.0f - 1.0f
            val scale: Float = 0.85f + hash01(tx, ty, 14).toFloat * 0.45f

            (theme.tag: @switch) match
              case MapTheme.EmeraldArchipelagoTag =>
                // Dense lush emerald forests (conifers + broadleaf groves) + coastal boulders
                if roll < 0.34 then addBroadleafTree(cx, cy, minClear * 0.92f, scale, tint, seed)
                else if roll < 0.62 then addConiferTree(cx, cy, minClear * 0.90f, scale, tint, seed)
                else if roll < 0.80 then
                  val gz: Float = terrain.heightAt(cx.toDouble, cy.toDouble).toFloat - BoulderEmbedDepth
                  val r: Float = math.min(minClear / (1.0f + BoulderRoughness), 0.42f * scale)
                  addBlob(cx, cy, gz, r, r * 0.88f, r * 0.72f, BoulderRoughness, PropKindBoulder, tint, seed)

              case MapTheme.VolcanicCalderaTag =>
                // Dramatic jagged obsidian spires + dark volcanic boulder clusters (no green foliage)
                if roll < 0.36 then addRockSpire(cx, cy, minClear * 0.85f, scale * 1.05f, tint, seed)
                else if roll < 0.72 then
                  val gz: Float = terrain.heightAt(cx.toDouble, cy.toDouble).toFloat - BoulderEmbedDepth
                  val r: Float = math.min(minClear / (1.0f + BoulderRoughness), 0.48f * scale)
                  addBlob(cx, cy, gz, r, r * 0.85f, r * 0.78f, BoulderRoughness, PropKindBoulder, tint, seed)

              case MapTheme.AlpineFjordTag =>
                // Dense tall snow-dusted Nordic pine forests + craggy slate rocks
                if roll < 0.56 then addConiferTree(cx, cy, minClear * 0.90f, scale * 1.05f, tint, seed)
                else if roll < 0.70 then addRockSpire(cx, cy, minClear * 0.85f, scale * 0.9f, tint, seed)
                else if roll < 0.84 then
                  val gz: Float = terrain.heightAt(cx.toDouble, cy.toDouble).toFloat - BoulderEmbedDepth
                  val r: Float = math.min(minClear / (1.0f + BoulderRoughness), 0.44f * scale)
                  addBlob(cx, cy, gz, r, r * 0.90f, r * 0.70f, BoulderRoughness, PropKindBoulder, tint, seed)

              case _ =>
                // FrontierCanyon: classic rocky boulders + occasional desert pine/spire
                if roll < 0.36 then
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
                  val gz: Float = terrain.heightAt(cx.toDouble, cy.toDouble).toFloat - BoulderEmbedDepth
                  addBlob(cx, cy, gz, rx, ry, rz, BoulderRoughness, PropKindBoulder, tint, seed)
                  if blockedNeighbors >= 3 && hash01(tx, ty, 8) < 0.50 then
                    val ang: Double = hash01(tx, ty, 9) * math.Pi * 2.0
                    val (subX, subY) = clampToBlocked(
                      cx,
                      cy,
                      cx + math.cos(ang).toFloat * 0.26f,
                      cy + math.sin(ang).toFloat * 0.26f,
                    )
                    val sgz: Float = terrain.heightAt(subX.toDouble, subY.toDouble).toFloat - BoulderEmbedDepth * 0.8f
                    addBlob(
                      subX,
                      subY,
                      sgz,
                      rx * CompanionScale,
                      ry * CompanionScale,
                      rz * CompanionScale,
                      BoulderRoughness,
                      PropKindBoulder,
                      -tint * 0.6f,
                      seed ^ 0x5a5a,
                    )
                else if roll < 0.52 then addRockSpire(cx, cy, minClear * 0.82f, scale * 0.8f, tint, seed)
        tx += 1
      ty += 1

    (vertBuf.result(), idxBuf.result(), nextVert - baseVertexOffset)
  end buildCliffProps

  /** Builds a 32-triangle unit subdivided octahedron as flat triangle triples. */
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
