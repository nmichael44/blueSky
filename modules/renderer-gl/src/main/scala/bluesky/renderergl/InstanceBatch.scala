package bluesky.renderergl

import bluesky.ui.SpriteKind
import java.nio.FloatBuffer
import scala.annotation.switch

/** Reusable zero-GC CPU instance buffer packing `glDrawElementsInstanced` quads (12 floats / 48 bytes each).
  *
  * Per-instance attribute layout:
  * - `aRect`   (`vec4`, floats 0..3):  `centerX, centerY, halfW, halfH`
  * - `aColor`  (`vec4`, floats 4..7):  `r, g, b, a`
  * - `aParams` (`vec4`, floats 8..11): `headingRad, shapeId, param1, param2`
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
    val base: Int = instanceCount * FloatsPerInstance
    if base + FloatsPerInstance > data.length then grow()
    data(base) = cx
    data(base + 1) = cy
    data(base + 2) = hw
    data(base + 3) = hh
    data(base + 4) = r
    data(base + 5) = g
    data(base + 6) = b
    data(base + 7) = a
    data(base + 8) = headingRad
    data(base + 9) = shapeId.toFloat
    data(base + 10) = param1
    data(base + 11) = param2
    instanceCount += 1
  end push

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
      val angle: Float = math.atan2(dy.toDouble, dx.toDouble).toFloat
      push(cx, cy, len * 0.5f, thickness * 0.5f, r, g, b, a, angle, LineBeamShape, glow, timeSeconds)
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
  inline val FloatsPerInstance = 12
  inline val BytesPerInstance = FloatsPerInstance * 4
  inline val DefaultInitialCapacity = 2048
  private inline val MinLineLength = 1e-4f

  // Analytical SDF shape IDs evaluated in the GPU fragment shader
  inline val SolidRectShape = 0
  inline val RingShape = 1
  inline val LineBeamShape = 2
  inline val MineralCrystalShape = 3
  inline val GasGeyserShape = 4
  inline val WorkerShape = 5
  inline val MarineShape = 6
  inline val ScoutShape = 7
  inline val ArtilleryTankShape = 8
  inline val CommandBaseShape = 9
  inline val BarracksShape = 10
  inline val SupplyDepotShape = 11
  inline val FactoryShape = 12
  inline val ProjectileShape = 13
  inline val SoftShadowShape = 14
  inline val HollowRectShape = 15

  def shapeIdFor(kind: SpriteKind): Int =
    (kind.tag: @switch) match
      case SpriteKind.WorkerTag        => WorkerShape
      case SpriteKind.MarineTag        => MarineShape
      case SpriteKind.ScoutTag         => ScoutShape
      case SpriteKind.ArtilleryTankTag => ArtilleryTankShape
      case SpriteKind.CommandBaseTag   => CommandBaseShape
      case SpriteKind.BarracksTag      => BarracksShape
      case SpriteKind.SupplyDepotTag   => SupplyDepotShape
      case SpriteKind.FactoryTag       => FactoryShape
      case other                       => throw IllegalStateException(s"Unhandled SpriteKind tag: $other")
  end shapeIdFor

end InstanceBatch
