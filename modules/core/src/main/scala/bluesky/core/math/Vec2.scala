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

  /** Unit vector in the same direction, or `Vec2.Zero` if this vector has zero length. */
  def normalized: Vec2 =
    val len: Fixed = length
    if len.isZero then Vec2.Zero else Vec2(x / len, y / len)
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
  val Zero: Vec2 = Vec2(Fixed.Zero, Fixed.Zero)
  val UnitX: Vec2 = Vec2(Fixed.One, Fixed.Zero)
  val UnitY: Vec2 = Vec2(Fixed.Zero, Fixed.One)

  def fromInts(x: Int, y: Int): Vec2 = Vec2(Fixed.fromInt(x), Fixed.fromInt(y))
end Vec2
