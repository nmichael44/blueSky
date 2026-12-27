package bluesky.renderergl

import bluesky.core.scenario.MapTheme
import bluesky.core.world.{ StaticMap, TerrainKind, Tile }
import bluesky.ui.{ DistanceField, TerrainHeight }

/** Rectangle of terrain drawn by one range of the index buffer, so that parts out of view can be skipped. */
final case class TerrainChunk(firstIndex: Int, indexCount: Int, area: MapArea)

/** Pure CPU builder for the 3D heightfield terrain mesh.
  *
  * Vertex format (`18` floats / `72` bytes per vertex):
  *   - `loc 0` (`vec3`): world position `(x, y, z)` in tiles
  *   - `loc 1` (`vec3`): unit surface normal
  *   - `loc 2` (`vec4`): material weights `(low ground, high ground and its cliffs, ramp, natural ridge)`
  *   - `loc 3` (`vec4`): smoothed distances in tiles `(rise, shore, ramp, base)`:
  *     - `rise`: from the foot of the closest cliff, positive up on the cliff and behind it, negative below it
  *     - `shore`: from the closest water, negative under water
  *     - `ramp`: from the border of the ramp, positive on it
  *     - `base`: from the center of the closest main base
  *   - `loc 4` (`vec4`): `(ambient occlusion, main base mask, vegetation, paving)`, the last two from `GroundCover`
  */
final case class TerrainMesh(vertices: Array[Float], indices: Array[Int], chunks: Vector[TerrainChunk]):
  def vertexCount: Int = vertices.length / TerrainMesh.FloatsPerVertex
end TerrainMesh

object TerrainMesh:
  inline val FloatsPerVertex = 18
  inline val BytesPerVertex = FloatsPerVertex * 4
  val AttribSizes: Vector[Int] = Vector(3, 3, 4, 4, 4)

  inline val PositionOffset = 0
  inline val NormalOffset = 3
  inline val WeightsOffset = 6
  inline val EdgesOffset = 10
  inline val CoverOffset = 14

  /** Main bases lie on plateaus that fit into this radius. */
  inline val MainBaseRadius = 27.0

  private inline val Sub = TerrainHeight.Subdivisions
  private inline val ChunkCells = 16 * Sub
  private inline val IndicesPerCell = 6
  private inline val FarFromAll = 1000.0
  private inline val AoRadiusTiles = 0.75
  private inline val AoStrength = 1.15f
  private inline val AoMin = 0.48f

  def build(
    map: StaticMap,
    terrain: TerrainHeight,
    theme: MapTheme,
    mainBasePositions: Vector[(Double, Double)],
  ): TerrainMesh =
    val (indices, chunks) = buildIndices(terrain)
    TerrainMesh(buildVertices(map, terrain, theme, mainBasePositions), indices, chunks)
  end build

  /** Whether the main bases of `theme` are built on armored platforms. */
  def hasArmoredBases(theme: MapTheme): Boolean = theme.tag != MapTheme.FrontierCanyonTag

  private def buildIndices(terrain: TerrainHeight): (Array[Int], Vector[TerrainChunk]) =
    val gw: Int = terrain.gridWidth
    val cellsX: Int = gw - 1
    val cellsY: Int = terrain.gridHeight - 1
    val indices: Array[Int] = new Array[Int](cellsX * cellsY * IndicesPerCell)
    val chunks = Vector.newBuilder[TerrainChunk]
    var pos: Int = 0
    for
      chunkY <- 0 until cellsY by ChunkCells
      chunkX <- 0 until cellsX by ChunkCells
    do
      val first: Int = pos
      val endX: Int = math.min(cellsX, chunkX + ChunkCells)
      val endY: Int = math.min(cellsY, chunkY + ChunkCells)
      var cy: Int = chunkY
      while cy < endY do
        var cx: Int = chunkX
        while cx < endX do
          val i00: Int = cy * gw + cx
          val i10: Int = i00 + 1
          val i01: Int = i00 + gw
          val i11: Int = i01 + 1
          indices(pos) = i00
          indices(pos + 1) = i10
          // The same diagonal as in TerrainHeight, which picks positions on this very surface
          if terrain.split00To11(cx, cy) then
            indices(pos + 2) = i11
            indices(pos + 3) = i00
          else
            indices(pos + 2) = i01
            indices(pos + 3) = i10
          indices(pos + 4) = i11
          indices(pos + 5) = i01
          pos += IndicesPerCell
          cx += 1
        cy += 1
      val area: MapArea =
        MapArea(chunkX.toDouble / Sub, chunkY.toDouble / Sub, endX.toDouble / Sub, endY.toDouble / Sub)
      chunks += TerrainChunk(first, pos - first, area)
    (indices, chunks.result())
  end buildIndices

  private def buildVertices(
    map: StaticMap,
    terrain: TerrainHeight,
    theme: MapTheme,
    mainBasePositions: Vector[(Double, Double)],
  ): Array[Float] =
    val gw: Int = terrain.gridWidth
    val gh: Int = terrain.gridHeight
    val count: Int = gw * gh
    val heights: IArray[Float] = terrain.rawVertexHeights
    val weights: Array[Float] = new Array[Float](count * 4)
    val isLow: Array[Boolean] = new Array[Boolean](count)
    val isWater: Array[Boolean] = new Array[Boolean](count)
    val isRamp: Array[Boolean] = new Array[Boolean](count)
    val isPlateauWall: Array[Boolean] = new Array[Boolean](count)
    classifyVertices(map, gw, gh, weights, isLow, isWater, isRamp, isPlateauWall)

    val rise: IArray[Float] = TerrainHeight.smoothDistance(gw, gh, isLow(_))
    val shore: IArray[Float] = TerrainHeight.smoothDistance(gw, gh, isWater(_))
    val ramp: IArray[Float] = TerrainHeight.smoothDistance(gw, gh, isRamp(_))
    val surface: Array[Float] = new Array[Float](count)
    var i: Int = 0
    while i < count do
      surface(i) = math.max(TerrainHeight.WaterLevel.toFloat, heights(i))
      i += 1
    val surroundings: IArray[Float] =
      DistanceField.blurred(IArray.unsafeFromArray(surface), gw, gh, math.round(AoRadiusTiles * Sub).toInt)

    val armored: Boolean = hasArmoredBases(theme)
    val out: Array[Float] = new Array[Float](count * FloatsPerVertex)
    var gy: Int = 0
    while gy < gh do
      var gx: Int = 0
      while gx < gw do
        val vi: Int = gy * gw + gx
        val o: Int = vi * FloatsPerVertex
        val wx: Double = gx.toDouble / Sub
        val wy: Double = gy.toDouble / Sub
        out(o) = wx.toFloat
        out(o + 1) = wy.toFloat
        out(o + 2) = heights(vi)
        writeNormal(terrain, gx, gy, out, o + NormalOffset)
        System.arraycopy(weights, vi * 4, out, o + WeightsOffset, 4)

        val base: Double = mainBasePositions.iterator
          .map((bx, by) => math.hypot(wx - bx, wy - by))
          .foldLeft(FarFromAll)(math.min)
        out(o + EdgesOffset) = rise(vi)
        out(o + EdgesOffset + 1) = shore(vi)
        out(o + EdgesOffset + 2) = -ramp(vi)
        out(o + EdgesOffset + 3) = base.toFloat

        // Includes the foot of the walls, so that armor reaches down to the ground
        val raised: Boolean = weights(vi * 4 + 1) > 0.0f || weights(vi * 4 + 2) > 0.0f || isPlateauWall(vi)
        out(o + CoverOffset) =
          Math.clamp(1.0f - math.max(0.0f, surroundings(vi) - heights(vi)) * AoStrength, AoMin, 1.0f)
        out(o + CoverOffset + 1) = if armored && raised && base <= MainBaseRadius then 1.0f else 0.0f
        out(o + CoverOffset + 2) = GroundCover.vegetationAt(wx, wy)
        out(o + CoverOffset + 3) = GroundCover.pavingAt(wx, wy)
        gx += 1
      gy += 1
    out
  end buildVertices

  /** Sets material weights and masks of every vertex from the 1..4 tiles touching it. */
  private def classifyVertices(
    map: StaticMap,
    gw: Int,
    gh: Int,
    weights: Array[Float],
    isLow: Array[Boolean],
    isWater: Array[Boolean],
    isRamp: Array[Boolean],
    isPlateauWall: Array[Boolean],
  ): Unit =
    var gy: Int = 0
    while gy < gh do
      var gx: Int = 0
      while gx < gw do
        var low: Boolean = false
        var high: Boolean = false
        var ramp: Boolean = false
        var plateauWall: Boolean = false
        var ridge: Boolean = false
        var ty: Int = TerrainHeight.firstTileAt(gy)
        while ty <= TerrainHeight.lastTileAt(gy, map.height) do
          var tx: Int = TerrainHeight.firstTileAt(gx)
          while tx <= TerrainHeight.lastTileAt(gx, map.width) do
            val tile: Tile = map.tiles(map.indexOf(tx, ty))
            if !tile.isWater then
              val tag: Int = tile.terrain.tag
              if tag == TerrainKind.WalkableTag then if tile.elevation > 0 then high = true else low = true
              else if tag == TerrainKind.UnbuildableTag then ramp = true
              else if tile.elevation > 0 then plateauWall = true
              else ridge = true
            tx += 1
          ty += 1

        val vi: Int = gy * gw + gx
        val w: Int = vi * 4
        val water: Boolean = !(low || high || ramp || plateauWall || ridge)
        if ramp then weights(w + 2) = 1.0f
        else if low || water then weights(w) = 1.0f
        else if high || plateauWall then weights(w + 1) = 1.0f
        else weights(w + 3) = 1.0f
        isLow(vi) = low || water
        isWater(vi) = water
        isRamp(vi) = ramp
        isPlateauWall(vi) = plateauWall
        gx += 1
      gy += 1
  end classifyVertices

  /** Normal from the height differences to the four neighbors, one-sided at the map's border. */
  private def writeNormal(terrain: TerrainHeight, gx: Int, gy: Int, out: Array[Float], offset: Int): Unit =
    val x0: Int = math.max(0, gx - 1)
    val x1: Int = math.min(terrain.gridWidth - 1, gx + 1)
    val y0: Int = math.max(0, gy - 1)
    val y1: Int = math.min(terrain.gridHeight - 1, gy + 1)
    val slopeX: Double = (terrain.vertexHeight(x1, gy) - terrain.vertexHeight(x0, gy)) * Sub / (x1 - x0)
    val slopeY: Double = (terrain.vertexHeight(gx, y1) - terrain.vertexHeight(gx, y0)) * Sub / (y1 - y0)
    val inverse: Double = 1.0 / math.sqrt(slopeX * slopeX + slopeY * slopeY + 1.0)
    out(offset) = (-slopeX * inverse).toFloat
    out(offset + 1) = (-slopeY * inverse).toFloat
    out(offset + 2) = inverse.toFloat
  end writeNormal

end TerrainMesh
