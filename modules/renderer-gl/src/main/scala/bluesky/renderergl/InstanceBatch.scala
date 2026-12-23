package bluesky.renderergl

import java.nio.FloatBuffer

/** Reusable zero-GC CPU instance buffer packing `glDrawElementsInstanced` quads (16 floats / 64 bytes each).
  *
  * Per-instance attribute layout:
  * - `aRect`   (`vec4`, floats 0..3):  `centerX, centerY, halfW, halfH`
  * - `aColor`  (`vec4`, floats 4..7):  `r, g, b, a`
  * - `aParams` (`vec4`, floats 8..11): `cos(heading), sin(heading), shapeId, param1`
  * - floats 12..15: `param2`, then unused by sprites
  *
  * Rotations are stored as cosine and sine, computed once per instance here instead of once per vertex on the GPU.
  * `ModelBatches` fills the same record with a different meaning.
  */
final class InstanceBatch(initialCapacity: Int = InstanceBatch.DefaultInitialCapacity):
  import InstanceBatch.*

  private var data: Array[Float] = new Array[Float](math.max(16, initialCapacity) * FloatsPerInstance)
  private var instanceCount: Int = 0

  def count: Int = instanceCount
  def floatCount: Int = instanceCount * FloatsPerInstance
  def capacity: Int = data.length / FloatsPerInstance

  def clear(): Unit =
    instanceCount = 0
  end clear

  def push(
    cx: Float,
    cy: Float,
    hw: Float,
    hh: Float,
    r: Float,
    g: Float,
    b: Float,
    a: Float,
    headingRad: Float,
    shapeId: Int,
    param1: Float,
    param2: Float,
  ): Unit =
    // Most sprites are not rotated
    val turned: Boolean = headingRad != 0.0f
    val c: Float = if turned then math.cos(headingRad.toDouble).toFloat else 1.0f
    val s: Float = if turned then math.sin(headingRad.toDouble).toFloat else 0.0f
    pushRecord(cx, cy, hw, hh, r, g, b, a, c, s, shapeId.toFloat, param1, param2)
  end push

  /** Packs one raw record; its last three floats are always 0. */
  private[renderergl] def pushRecord(
    f0: Float,
    f1: Float,
    f2: Float,
    f3: Float,
    f4: Float,
    f5: Float,
    f6: Float,
    f7: Float,
    f8: Float,
    f9: Float,
    f10: Float,
    f11: Float,
    f12: Float,
  ): Unit =
    val base: Int = instanceCount * FloatsPerInstance
    if base + FloatsPerInstance > data.length then grow()
    data(base) = f0
    data(base + 1) = f1
    data(base + 2) = f2
    data(base + 3) = f3
    data(base + 4) = f4
    data(base + 5) = f5
    data(base + 6) = f6
    data(base + 7) = f7
    data(base + 8) = f8
    data(base + 9) = f9
    data(base + 10) = f10
    data(base + 11) = f11
    data(base + 12) = f12
    data(base + 13) = 0.0f
    data(base + 14) = 0.0f
    data(base + 15) = 0.0f
    instanceCount += 1
  end pushRecord

  /** Packs an oriented line segment `(x0, y0) -> (x1, y1)` with world-space width `thickness`. */
  def pushLine(
    x0: Float,
    y0: Float,
    x1: Float,
    y1: Float,
    thickness: Float,
    r: Float,
    g: Float,
    b: Float,
    a: Float,
    glow: Float,
    timeSeconds: Float,
  ): Unit =
    val dx: Float = x1 - x0
    val dy: Float = y1 - y0
    val len: Float = math.hypot(dx.toDouble, dy.toDouble).toFloat
    if len > MinLineLength then
      val cx: Float = (x0 + x1) * 0.5f
      val cy: Float = (y0 + y1) * 0.5f
      val shape: Float = LineBeamShape.toFloat
      // The normalized direction already is the cosine and sine of the line's angle
      pushRecord(cx, cy, len * 0.5f, thickness * 0.5f, r, g, b, a, dx / len, dy / len, shape, glow, timeSeconds)
  end pushLine

  /** Appends all packed instances at `target`'s current position (one bulk copy, advancing the position).
    *
    * Used to write several batches back-to-back straight into a mapped GPU buffer region.
    */
  def appendTo(target: FloatBuffer): Unit =
    if instanceCount > 0 then target.put(data, 0, floatCount)
  end appendTo

  /** Exposes packed float at raw index for deterministic headless unit tests. */
  def rawFloatAt(index: Int): Float = data(index)

  private def grow(): Unit =
    val expanded: Array[Float] = new Array[Float](data.length * 2)
    System.arraycopy(data, 0, expanded, 0, data.length)
    data = expanded
  end grow

end InstanceBatch

object InstanceBatch:
  inline val FloatsPerInstance = 16
  inline val BytesPerInstance = FloatsPerInstance * 4
  inline val DefaultInitialCapacity = 2048
  private inline val MinLineLength = 1e-4f

  // Analytical SDF shape IDs evaluated in the GPU fragment shader
  inline val SolidRectShape = 0
  inline val RingShape = 1
  inline val LineBeamShape = 2
  inline val ProjectileShape = 3
  inline val HollowRectShape = 4

end InstanceBatch
