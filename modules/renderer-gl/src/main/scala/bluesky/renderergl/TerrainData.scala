package bluesky.renderergl

import bluesky.core.world.{ StaticMap, TerrainKind }
import java.nio.ByteBuffer
import scala.annotation.switch

/** Encodes a `StaticMap` into an `RGBA8` texel array (`1 texel = 1 tile`) for top-down GPU minimap shading.
  *
  * Channel layout:
  * - `R`: terrain kind (`0 = Walkable`, `32 = Citadel`, `64 = Water/Lava`, `128 = Ramp`, `255 = Cliff`)
  * - `G`: normalized elevation (`0..255`, where `0 = low ground`, `128 = level 1`, `255 = level >= 2`)
  * - `B`: deterministic per-tile hash byte for subtle procedural surface variation
  * - `A`: `255`
  */
object TerrainData:
  inline val ChannelsPerTile = 4
  inline val WalkableCode = 0
  inline val CitadelCode = 32
  inline val WaterCode = 64
  inline val RampCode = 128
  inline val BlockedCode = 255
  private inline val ElevationStep = 128
  private inline val MaxByte = 255
  private inline val HashMulX = 73
  private inline val HashMulY = 151
  private inline val HashXor = 37
  private inline val CitadelRadiusSq = 27.0 * 27.0

  def encodeRgbaBytes(map: StaticMap): Array[Byte] =
    encodeRgbaBytes(map, Vector.empty)
  end encodeRgbaBytes

  def encodeRgbaBytes(map: StaticMap, mainBasePositions: Vector[(Double, Double)]): Array[Byte] =
    val tileCount: Int = map.width * map.height
    val out: Array[Byte] = new Array[Byte](tileCount * ChannelsPerTile)
    val checkCitadel: Boolean = mainBasePositions.nonEmpty
    var ty: Int = 0
    while ty < map.height do
      var tx: Int = 0
      while tx < map.width do
        val tileIdx: Int = ty * map.width + tx
        val tile = map.tiles(tileIdx)
        val kindByte: Int =
          if tile.isWater then WaterCode
          else
            (tile.terrain.tag: @switch) match
              case TerrainKind.WalkableTag =>
                val isCitadel: Boolean = checkCitadel && tile.elevation > 0 && mainBasePositions.exists: (bx, by) =>
                  val dx: Double = (tx.toDouble + 0.5) - bx
                  val dy: Double = (ty.toDouble + 0.5) - by
                  dx * dx + dy * dy <= CitadelRadiusSq
                if isCitadel then CitadelCode else WalkableCode
              case TerrainKind.UnbuildableTag => RampCode
              case TerrainKind.BlockedTag     => BlockedCode
              case other                      => throw IllegalStateException(s"Unhandled TerrainKind tag: $other")
        val elevByte: Int = math.min(MaxByte, math.max(0, tile.elevation) * ElevationStep)
        val variationByte: Int = ((tx * HashMulX) ^ (ty * HashMulY) ^ HashXor) & MaxByte
        val base: Int = tileIdx * ChannelsPerTile
        out(base) = kindByte.toByte
        out(base + 1) = elevByte.toByte
        out(base + 2) = variationByte.toByte
        out(base + 3) = MaxByte.toByte
        tx += 1
      ty += 1
    out
  end encodeRgbaBytes

  def writeIntoBuffer(
    map: StaticMap,
    target: ByteBuffer,
    mainBasePositions: Vector[(Double, Double)] = Vector.empty,
  ): Unit =
    target.clear()
    target.put(encodeRgbaBytes(map, mainBasePositions))
    target.flip()
  end writeIntoBuffer

end TerrainData
