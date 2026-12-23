package bluesky.ui

/** A rotation around the vertical axis, stored as the cosine and sine of its angle (`0` = east, `Pi / 2` = south).
  *
  * That is also the direction it points in, so a known direction becomes a rotation without any trigonometry.
  */
final case class Rotation(cos: Float, sin: Float)

object Rotation:
  val East: Rotation = Rotation(1.0f, 0.0f)
  val West: Rotation = Rotation(-1.0f, 0.0f)

  /** No turn at all: a part keeps the direction it has in the model. */
  val Unturned: Rotation = East

  def ofAngle(radians: Double): Rotation =
    Rotation(math.cos(radians).toFloat, math.sin(radians).toFloat)
  end ofAngle

  /** Points along `(dx, dy)`, which must not be zero. */
  def along(dx: Double, dy: Double): Rotation =
    val length: Double = math.sqrt(dx * dx + dy * dy)
    Rotation((dx / length).toFloat, (dy / length).toFloat)
  end along

end Rotation
