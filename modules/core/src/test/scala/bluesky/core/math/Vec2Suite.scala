package bluesky.core.math

import munit.ScalaCheckSuite
import org.scalacheck.Gen
import org.scalacheck.Prop.*

final class Vec2Suite extends ScalaCheckSuite:

  private inline val CoordRange = 500
  private inline val NormalizeToleranceRaw = 16L

  private val genVec2: Gen[Vec2] =
    for
      x <- Gen.choose(-CoordRange, CoordRange)
      y <- Gen.choose(-CoordRange, CoordRange)
    yield Vec2.fromInts(x, y)

  test("basic vector arithmetic and products"):
    val a: Vec2 = Vec2.fromInts(3, 4)
    val b: Vec2 = Vec2.fromInts(1, -2)
    assertEquals(a + b, Vec2.fromInts(4, 2))
    assertEquals(a - b, Vec2.fromInts(2, 6))
    assertEquals(-a, Vec2.fromInts(-3, -4))
    assertEquals(a * Fixed.fromInt(2), Vec2.fromInts(6, 8))
    assertEquals(a.dot(b), Fixed.fromInt(-5))
    assertEquals(a.cross(b), Fixed.fromInt(-10))

  test("exact Pythagorean lengths and distances"):
    assertEquals(Vec2.fromInts(3, 4).length, Fixed.fromInt(5))
    assertEquals(Vec2.fromInts(5, 12).length, Fixed.fromInt(13))
    assertEquals(Vec2.fromInts(1, 1).distanceTo(Vec2.fromInts(4, 5)), Fixed.fromInt(5))

  test("normalized zero vector returns Vec2.Zero"):
    assertEquals(Vec2.Zero.normalized, Vec2.Zero)

  test("clampLength preserves shorter vectors and caps longer vectors"):
    val v: Vec2 = Vec2.fromInts(6, 8) // length 10
    assertEquals(v.clampLength(Fixed.fromInt(15)), v)
    val clamped: Vec2 = v.clampLength(Fixed.fromInt(5))
    assertEquals(clamped, Vec2.fromInts(3, 4))

  property("normalized non-zero vectors have length approximately 1"):
    forAll(genVec2.suchThat(!_.isZero)): (v: Vec2) =>
      val lenDiff: Long = (v.normalized.length - Fixed.One).abs.raw
      assert(lenDiff <= NormalizeToleranceRaw, s"expected ~1.0, got ${v.normalized.length.toDouble} for $v")

end Vec2Suite
