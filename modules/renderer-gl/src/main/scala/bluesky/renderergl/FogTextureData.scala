package bluesky.renderergl

import bluesky.core.world.VisionGrid
import java.nio.ByteBuffer

/** Encodes a player's `VisionGrid` into an `R8` GPU texture (`0 = Unexplored`, `128 = Shroud`, `255 = Visible`). */
object FogTextureData:
  inline val UnexploredValue = 0
  inline val ShroudValue = 128
  inline val VisibleValue = 255

  // Indexed by VisionGrid cell byte (`0 = Unexplored`, `1 = Shroud`, `2 = Visible`).
  private val VisibilityLut: IArray[Byte] = IArray(UnexploredValue.toByte, ShroudValue.toByte, VisibleValue.toByte)

  def encodeInto(vision: VisionGrid, target: Array[Byte]): Unit =
    val w: Int = vision.width
    val h: Int = vision.height
    val limit: Int = target.length
    var ty: Int = 0
    while ty < h do
      val rowOffset: Int = ty * w
      var tx: Int = 0
      while tx < w do
        val idx: Int = rowOffset + tx
        if idx < limit then
          val vis: Int = vision.visibilityAt(tx, ty).toInt
          target(idx) = if vis >= 0 && vis < VisibilityLut.length then VisibilityLut(vis) else UnexploredValue.toByte
        tx += 1
      ty += 1
  end encodeInto

  def writeIntoBuffer(vision: VisionGrid, scratch: Array[Byte], target: ByteBuffer): Unit =
    encodeInto(vision, scratch)
    target.clear()
    target.put(scratch, 0, math.min(scratch.length, vision.width * vision.height))
    target.flip()
  end writeIntoBuffer

end FogTextureData
