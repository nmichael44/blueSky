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

  /** Unit vector in the same direction, or `Vec2.Zero` if this vector has zero length.
    *
    * Scales raw coordinates into `[2^29, 2^30)` before computing length so short vectors keep full precision and
    * large vectors never overflow `Long`.
    */
  def normalized: Vec2 =
    if x.isZero && y.isZero then Vec2.Zero
    else
      val rx: Long = x.raw
      val ry: Long = y.raw
      val absX: Long = Vec2.unsignedAbs(rx)
      val absY: Long = Vec2.unsignedAbs(ry)
      val shift: Int = java.lang.Long.numberOfLeadingZeros(absX | absY) - Vec2.NormalizeTargetLeadingZeros
      val scaledAbsX: Long = if shift >= 0 then absX << shift else absX >>> -shift
      val scaledAbsY: Long = if shift >= 0 then absY << shift else absY >>> -shift
      val len: Long = Fixed.isqrtLong((scaledAbsX * scaledAbsX) + (scaledAbsY * scaledAbsY))
      val ux: Long = (scaledAbsX << Fixed.FractionalBits) / len
      val uy: Long = (scaledAbsY << Fixed.FractionalBits) / len
      Vec2(
        Fixed.fromRaw(if rx < 0L then -ux else ux),
        Fixed.fromRaw(if ry < 0L then -uy else uy),
      )
  end normalized

  /** Clamps vector magnitude to at most `maxLength`. */
  def clampLength(maxLength: Fixed): Vec2 =
    val lenSq: Fixed = lengthSquared
    val maxSq: Fixed = maxLength * maxLength
    if lenSq <= maxSq || lenSq.isZero then this
    else
      val len: Fixed = lenSq.sqrt
      Vec2((x * maxLength) / len, (y * maxLength) / len)
  end clampLength

end Vec2

object Vec2:
  private inline val SignShift = 63
  // Target leading zeros for `max(|x|, |y|)` so it lies in `[2^29, 2^30)` and `x^2 + y^2 < 2^61 < Long.MaxValue`.
  private inline val NormalizeTargetLeadingZeros = 34

  val Zero: Vec2 = Vec2(Fixed.Zero, Fixed.Zero)
  val UnitX: Vec2 = Vec2(Fixed.One, Fixed.Zero)
  val UnitY: Vec2 = Vec2(Fixed.Zero, Fixed.One)

  def fromInts(x: Int, y: Int): Vec2 = Vec2(Fixed.fromInt(x), Fixed.fromInt(y))

  private inline def unsignedAbs(value: Long): Long =
    val mask: Long = value >> SignShift
    (value ^ mask) - mask
  end unsignedAbs
end Vec2
