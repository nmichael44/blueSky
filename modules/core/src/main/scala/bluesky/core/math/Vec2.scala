package bluesky.core.math

final case class Vec2(x: Fixed, y: Fixed) derives CanEqual:
  def +(other: Vec2): Vec2 = Vec2(x + other.x, y + other.y)
  def -(other: Vec2): Vec2 = Vec2(x - other.x, y - other.y)
  def unary_- : Vec2 = Vec2(-x, -y)

  def *(scalar: Fixed): Vec2 = Vec2(x * scalar, y * scalar)
  def /(scalar: Fixed): Vec2 = Vec2(x / scalar, y / scalar)

  def dot(other: Vec2): Fixed = (x * other.x) + (y * other.y)

  /** 2D scalar cross product (z-component of 3D cross product). */
  def cross(other: Vec2): Fixed = (x * other.y) - (y * other.x)

  def lengthSquared: Fixed = (x * x) + (y * y)
  def length: Fixed = lengthSquared.sqrt

  def distanceSquaredTo(other: Vec2): Fixed =
    val dx: Fixed = other.x - x
    val dy: Fixed = other.y - y
    (dx * dx) + (dy * dy)
  end distanceSquaredTo

  def distanceTo(other: Vec2): Fixed = distanceSquaredTo(other).sqrt

  def isZero: Boolean = x.isZero && y.isZero

  /** Unit vector in the same direction, or `Vec2.Zero` if this vector has zero
    * length.
    *
    * Scales raw coordinates into `[2^29, 2^30)` before computing length so
    * short vectors keep full precision and large vectors never overflow `Long`.
    */
  def normalized: Vec2 =
    val rx: Long = x.raw
    val ry: Long = y.raw
    if rx == 0L then
      if ry == 0L then Vec2.Zero
      else if ry > 0L then Vec2.UnitY
      else Vec2.NegUnitY
    else if ry == 0L then if rx > 0L then Vec2.UnitX else Vec2.NegUnitX
    else
      val shift: Int = Vec2.scaleShift(rx, ry)
      val scaledAbsX: Long = Vec2.scaledAbs(rx, shift)
      val scaledAbsY: Long = Vec2.scaledAbs(ry, shift)
      val len: Long =
        Fixed.isqrtLong((scaledAbsX * scaledAbsX) + (scaledAbsY * scaledAbsY))
      val ux: Long = (scaledAbsX << Fixed.FractionalBits) / len
      val uy: Long = (scaledAbsY << Fixed.FractionalBits) / len
      Vec2(
        Fixed.fromRaw(if rx < 0L then -ux else ux),
        Fixed.fromRaw(if ry < 0L then -uy else uy)
      )
  end normalized

  /** Clamps vector magnitude to at most `maxLength`, which must not be
    * negative. Scaled like `normalized`, for the same reasons.
    */
  def clampLength(maxLength: Fixed): Vec2 =
    if isZero then this
    else
      val shift: Int = Vec2.scaleShift(x.raw, y.raw)
      val scaledAbsX: Long = Vec2.scaledAbs(x.raw, shift)
      val scaledAbsY: Long = Vec2.scaledAbs(y.raw, shift)
      val len: Long =
        Fixed.isqrtLong((scaledAbsX * scaledAbsX) + (scaledAbsY * scaledAbsY))
      // `len <= maxLength << shift`, without an overflow
      val isShortEnough: Boolean =
        if shift >= 0 then ((len - 1L) >> shift) < maxLength.raw
        else len <= (maxLength.raw >> -shift)
      if isShortEnough then this
      else
        val clampedX: Long = Vec2.scaleBack(scaledAbsX, maxLength.raw, len)
        val clampedY: Long = Vec2.scaleBack(scaledAbsY, maxLength.raw, len)
        Vec2(
          Fixed.fromRaw(if x.isNegative then -clampedX else clampedX),
          Fixed.fromRaw(if y.isNegative then -clampedY else clampedY)
        )
  end clampLength

end Vec2

object Vec2:
  // Target leading zeros for `max(|x|, |y|)` so it lies in `[2^29, 2^30)` and `x^2 + y^2 < 2^61 < Long.MaxValue`.
  private inline val NormalizeTargetLeadingZeros = 34
  // `scaledAbs` is less than 2^30, so up to here its product with a length fits into a `Long`.
  private inline val MaxExactLength = 1L << 33

  val Zero: Vec2 = Vec2(Fixed.Zero, Fixed.Zero)
  val UnitX: Vec2 = Vec2(Fixed.One, Fixed.Zero)
  val UnitY: Vec2 = Vec2(Fixed.Zero, Fixed.One)

  private val NegUnitX: Vec2 = Vec2(Fixed.NegOne, Fixed.Zero)
  private val NegUnitY: Vec2 = Vec2(Fixed.Zero, Fixed.NegOne)

  def fromInts(x: Int, y: Int): Vec2 = Vec2(Fixed.fromInt(x), Fixed.fromInt(y))

  // `abs(Long.MinValue)` stays `Long.MinValue` (`2^63` unsigned), which `numberOfLeadingZeros` and `>>>` handle.
  private def scaleShift(rx: Long, ry: Long): Int =
    java.lang.Long.numberOfLeadingZeros(
      java.lang.Math.abs(rx) | java.lang.Math.abs(ry)
    ) - NormalizeTargetLeadingZeros
  end scaleShift

  private def scaledAbs(raw: Long, shift: Int): Long =
    val rawAbs = java.lang.Math.abs(raw)
    if shift >= 0 then rawAbs << shift else rawAbs >>> -shift
  end scaledAbs

  /** `scaled * maxLength / len` */
  private def scaleBack(scaled: Long, maxLength: Long, len: Long): Long =
    if maxLength <= MaxExactLength then scaled * maxLength / len
    else (BigInt(scaled) * maxLength / len).toLong
  end scaleBack
end Vec2
