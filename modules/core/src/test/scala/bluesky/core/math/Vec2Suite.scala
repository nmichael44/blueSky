package bluesky.core.math

import munit.ScalaCheckSuite
import org.scalacheck.Gen
import org.scalacheck.Prop.*

final class Vec2Suite extends ScalaCheckSuite:

  private inline val CoordRange = 500
  private inline val ShortRawRange = 512L
  private inline val NormalizeToleranceRaw = 4L

  private val genVec2: Gen[Vec2] =
    for
      x <- Gen.choose(-CoordRange, CoordRange)
      y <- Gen.choose(-CoordRange, CoordRange)
    yield Vec2.fromInts(x, y)

  private val genShortVec2: Gen[Vec2] =
    for
      x <- Gen.choose(-ShortRawRange, ShortRawRange)
      y <- Gen.choose(-ShortRawRange, ShortRawRange)
    yield Vec2(Fixed.fromRaw(x), Fixed.fromRaw(y))

  private val genFullRangeVec2: Gen[Vec2] =
    for
      x <- Gen.choose(Long.MinValue, Long.MaxValue)
      y <- Gen.choose(Long.MinValue, Long.MaxValue)
    yield Vec2(Fixed.fromRaw(x), Fixed.fromRaw(y))

  private def assertUnitVector(v: Vec2): Unit =
    val unit: Vec2 = v.normalized
    val len: Fixed = unit.length
    assert(len <= Fixed.One, s"expected length <= 1.0, got ${len.toDouble} (${len.raw} raw) for $v -> $unit")
    val lenDiff: Long = (Fixed.One - len).raw
    assert(lenDiff <= NormalizeToleranceRaw, s"expected ~1.0, got ${len.toDouble} (${len.raw} raw) for $v -> $unit")
    if v.x.isZero then assertEquals(unit.x, Fixed.Zero, s"expected zero x for $v -> $unit")
    else if v.x.isPositive then assert(unit.x >= Fixed.Zero, s"x sign flipped for $v -> $unit")
    else assert(unit.x <= Fixed.Zero, s"x sign flipped for $v -> $unit")
    if v.y.isZero then assertEquals(unit.y, Fixed.Zero, s"expected zero y for $v -> $unit")
    else if v.y.isPositive then assert(unit.y >= Fixed.Zero, s"y sign flipped for $v -> $unit")
    else assert(unit.y <= Fixed.Zero, s"y sign flipped for $v -> $unit")
  end assertUnitVector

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

  test("clampLength is exact for vectors as short as one step of a unit"):
    val maxLength: Fixed = Fixed.fromRatio(3L, 20L)
    val maxRaw: Double = maxLength.raw.toDouble
    (1 to 200).foreach: i =>
      val long: Vec2 = Vec2(Fixed.fromRatio(i.toLong, 100L), Fixed.fromRatio(-17L, 100L))
      val clamped: Vec2 = long.clampLength(maxLength)
      val lengthRaw: Double = math.hypot(clamped.x.raw.toDouble, clamped.y.raw.toDouble)
      assert((lengthRaw - maxRaw).abs <= 2.0, s"$long is clamped to a length of $lengthRaw instead of $maxRaw")

  test("clampLength handles very long and very short vectors"):
    assertEquals(Vec2.fromInts(50000, 0).clampLength(Fixed.One), Vec2.UnitX)
    assertEquals(Vec2.fromInts(600000, -800000).clampLength(Fixed.fromInt(5)), Vec2.fromInts(3, -4))
    assertEquals(Vec2.fromInts(600000, 800000).clampLength(Fixed.fromInt(500000)), Vec2.fromInts(300000, 400000))
    assertEquals(Vec2(Fixed.Epsilon, -Fixed.Epsilon).clampLength(Fixed.Zero), Vec2.Zero)
    assertEquals(Vec2(Fixed.fromRaw(60L), Fixed.fromRaw(80L)).clampLength(Fixed.fromRaw(50L)).x, Fixed.fromRaw(30L))

  test("normalized handles extreme raw boundaries without overflow"):
    val boundaries: Vector[Vec2] = Vector(
      Vec2(Fixed.Epsilon, Fixed.Zero),
      Vec2(-Fixed.Epsilon, Fixed.Zero),
      Vec2(Fixed.Zero, Fixed.Epsilon),
      Vec2(Fixed.Zero, -Fixed.Epsilon),
      Vec2(Fixed.Epsilon, Fixed.Epsilon),
      Vec2(-Fixed.Epsilon, Fixed.Epsilon),
      Vec2(Fixed.Epsilon, -Fixed.Epsilon),
      Vec2(-Fixed.Epsilon, -Fixed.Epsilon),
      Vec2(Fixed.MaxValue, Fixed.Zero),
      Vec2(Fixed.MinValue, Fixed.Zero),
      Vec2(Fixed.Zero, Fixed.MaxValue),
      Vec2(Fixed.Zero, Fixed.MinValue),
      Vec2(Fixed.MaxValue, Fixed.MaxValue),
      Vec2(Fixed.MinValue, Fixed.MinValue),
      Vec2(Fixed.MaxValue, Fixed.MinValue),
      Vec2(Fixed.Epsilon, Fixed.MaxValue),
    )
    boundaries.foreach(assertUnitVector)
    assertEquals(Vec2(Fixed.Epsilon, Fixed.Zero).normalized, Vec2.UnitX)
    assertEquals(Vec2(-Fixed.Epsilon, Fixed.Zero).normalized, Vec2(Fixed.NegOne, Fixed.Zero))
    assertEquals(Vec2(Fixed.MinValue, Fixed.Zero).normalized, Vec2(Fixed.NegOne, Fixed.Zero))
    assertEquals(Vec2(Fixed.Zero, Fixed.Epsilon).normalized, Vec2.UnitY)
    assertEquals(Vec2(Fixed.Zero, -Fixed.Epsilon).normalized, Vec2(Fixed.Zero, Fixed.NegOne))
    assertEquals(Vec2(Fixed.Zero, Fixed.MinValue).normalized, Vec2(Fixed.Zero, Fixed.NegOne))

  test("normalized is invariant under power-of-two scaling of short vectors"):
    val samples: Vector[(Long, Long)] = Vector(
      (1L, 0L),
      (0L, -1L),
      (1L, 1L),
      (-3L, 4L),
      (5L, -12L),
      (17L, 29L),
      (-255L, 13L),
      (300L, -1L),
    )
    samples.foreach: (rx, ry) =>
      val tiny: Vec2 = Vec2(Fixed.fromRaw(rx), Fixed.fromRaw(ry))
      val scaled: Vec2 = Vec2(Fixed.fromRaw(rx << Fixed.FractionalBits), Fixed.fromRaw(ry << Fixed.FractionalBits))
      assertEquals(tiny.normalized, scaled.normalized)

  property("normalized non-zero vectors have length approximately 1"):
    forAll(genVec2.suchThat(!_.isZero))(assertUnitVector)

  property("normalized very short vectors in all directions have length approximately 1"):
    forAll(genShortVec2.suchThat(!_.isZero))(assertUnitVector)

  property("clampLength never makes a vector longer than the maximum, or turns it around"):
    forAll(genFullRangeVec2, Gen.choose(0L, Long.MaxValue)): (v, maxRaw) =>
      val clamped: Vec2 = v.clampLength(Fixed.fromRaw(maxRaw))
      val lengthRaw: Double = math.hypot(clamped.x.raw.toDouble, clamped.y.raw.toDouble)
      // Lengths are only as exact as the 30 bits that the vector is scaled to.
      assert(lengthRaw <= maxRaw.toDouble * (1.0 + 1e-8) + 1.0, s"$v clamped to $maxRaw raw is $clamped")
      assert(!clamped.x.isPositive || v.x.isPositive, s"x sign flipped for $v -> $clamped")
      assert(!clamped.y.isPositive || v.y.isPositive, s"y sign flipped for $v -> $clamped")

  property("normalized full-range vectors have length approximately 1"):
    forAll(genFullRangeVec2.suchThat(!_.isZero))(assertUnitVector)

end Vec2Suite
