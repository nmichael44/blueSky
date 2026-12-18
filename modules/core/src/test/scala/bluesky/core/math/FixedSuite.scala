package bluesky.core.math

import munit.ScalaCheckSuite
import org.scalacheck.Gen
import org.scalacheck.Prop.*

final class FixedSuite extends ScalaCheckSuite:

  private inline val FractionalBits = 16
  private inline val SafeCoordBound = 100_000L << FractionalBits
  private inline val SmallBound = 10_000L << FractionalBits
  private inline val LargePositiveVal = 500_000
  private inline val SqrtFastMaxRaw = Long.MaxValue >> FractionalBits
  private inline val OneLong = 1L
  private inline val TwoLong = 2L
  private inline val ThreeLong = 3L
  private inline val FourLong = 4L
  private inline val OneInt = 1
  private inline val MaxFastShiftBit = 46

  private val genCoordFixed: Gen[Fixed] =
    Gen.choose(-SafeCoordBound, SafeCoordBound).map(Fixed.fromRaw)

  private val genNonZeroSmallFixed: Gen[Fixed] =
    Gen.choose(-SmallBound, SmallBound).suchThat(_ != 0L).map(Fixed.fromRaw)

  private val genNonNegativeFixed: Gen[Fixed] =
    Gen.choose(0L, SafeCoordBound).map(Fixed.fromRaw)

  private val genFullRangeNonNegativeFixed: Gen[Fixed] =
    Gen.oneOf(
      Gen.choose(0L, SqrtFastMaxRaw),
      Gen.choose(SqrtFastMaxRaw, Long.MaxValue),
    ).map(Fixed.fromRaw)

  private def assertSqrtFloorInvariant(x: Fixed): Unit =
    val r: Fixed = x.sqrt
    val rRaw: BigInt = BigInt(r.raw)
    val xShifted: BigInt = BigInt(x.raw) << FractionalBits
    assert(rRaw * rRaw <= xShifted, s"sqrt($x) = $r squared exceeds input")
    assert((rRaw + 1) * (rRaw + 1) > xShifted, s"sqrt($x) = $r is not floor")
  end assertSqrtFloorInvariant

  test("basic constants and conversions"):
    assertEquals(Fixed.fromInt(0), Fixed.Zero)
    assertEquals(Fixed.fromInt(1), Fixed.One)
    assertEquals(Fixed.fromInt(-1), Fixed.NegOne)
    assertEquals(Fixed.fromRatio(1L, 2L), Fixed.Half)
    assertEquals(Fixed.fromRatio(3L, 8L).toDouble, 0.375)
    assertEquals(Fixed.fromRatio(-5L, 4L).toDouble, -1.25)

  test("fromRatio throws on division by zero"):
    intercept[ArithmeticException](Fixed.fromRatio(1L, 0L))

  test("division by zero throws and divOption returns None"):
    intercept[ArithmeticException](Fixed.One / Fixed.Zero)
    assertEquals(Fixed.One.divOption(Fixed.Zero), None)
    assertEquals(Fixed.fromInt(6).divOption(Fixed.fromInt(2)), Some(Fixed.fromInt(3)))

  test("squared uses fixed-point multiplication"):
    assertEquals(Fixed.fromInt(3).squared, Fixed.fromInt(9))
    assertEquals(Fixed.Half.squared, Fixed.fromRatio(1L, 4L))

  test("large multiplication does not overflow intermediate 64-bit product"):
    // 500_000 * 500_000 = 250_000_000_000; raw^2 would overflow signed 64-bit without multiplyHigh
    val a: Fixed = Fixed.fromInt(LargePositiveVal)
    val product: Fixed = a * a
    assertEquals(product, Fixed.fromLong(250_000_000_000L))

  test("sqrt exact values and negative rejection"):
    assertEquals(Fixed.Zero.sqrt, Fixed.Zero)
    assertEquals(Fixed.One.sqrt, Fixed.One)
    assertEquals(Fixed.fromInt(4).sqrt, Fixed.fromInt(2))
    assertEquals(Fixed.fromInt(9).sqrt, Fixed.fromInt(3))
    assertEquals(Fixed.fromRatio(1L, 4L).sqrt, Fixed.Half)
    intercept[IllegalArgumentException](Fixed.NegOne.sqrt)

  test("sqrt boundary values across isqrtLong and isqrtBigInt transition"):
    val boundaries: Vector[Fixed] = Vector(
      Fixed.Zero,
      Fixed.Epsilon,
      Fixed.fromRaw(TwoLong),
      Fixed.fromRaw(ThreeLong),
      Fixed.fromRaw(FourLong),
      Fixed.fromRaw(SqrtFastMaxRaw - OneLong),
      Fixed.fromRaw(SqrtFastMaxRaw),
      Fixed.fromRaw(SqrtFastMaxRaw + OneLong),
      Fixed.MaxValue,
    )
    boundaries.foreach(assertSqrtFloorInvariant)

    for bit <- OneInt to MaxFastShiftBit do
      val p: Long = OneLong << bit
      assertSqrtFloorInvariant(Fixed.fromRaw(p - OneLong))
      assertSqrtFloorInvariant(Fixed.fromRaw(p))
      assertSqrtFloorInvariant(Fixed.fromRaw(p + OneLong))

  test("rounding operations for positive and negative fractions"):
    val posQuarter: Fixed = Fixed.fromRatio(5L, 4L) // 1.25
    val posThreeQuarters: Fixed = Fixed.fromRatio(7L, 4L) // 1.75
    val negQuarter: Fixed = Fixed.fromRatio(-5L, 4L) // -1.25
    val negThreeQuarters: Fixed = Fixed.fromRatio(-7L, 4L) // -1.75

    assertEquals(posQuarter.toInt, 1)
    assertEquals(posQuarter.floorInt, 1)
    assertEquals(posQuarter.ceilInt, 2)
    assertEquals(posQuarter.roundInt, 1)

    assertEquals(posThreeQuarters.roundInt, 2)

    assertEquals(negQuarter.toInt, -1)
    assertEquals(negQuarter.floorInt, -2)
    assertEquals(negQuarter.ceilInt, -1)
    assertEquals(negQuarter.roundInt, -1)

    assertEquals(negThreeQuarters.roundInt, -2)

  test("clamp, abs, min, max"):
    val low: Fixed = Fixed.fromInt(-5)
    val high: Fixed = Fixed.fromInt(5)
    assertEquals(Fixed.fromInt(-10).clamp(low, high), low)
    assertEquals(Fixed.fromInt(10).clamp(low, high), high)
    assertEquals(Fixed.fromInt(2).clamp(low, high), Fixed.fromInt(2))
    assertEquals(Fixed.fromInt(-7).abs, Fixed.fromInt(7))
    assertEquals(Fixed.min(low, high), low)
    assertEquals(Fixed.max(low, high), high)

  property("multiplication matches exact BigInt floor-shifted reference"):
    forAll(genCoordFixed, genCoordFixed): (a: Fixed, b: Fixed) =>
      val expected: Long = ((BigInt(a.raw) * BigInt(b.raw)) >> FractionalBits).toLong
      assertEquals((a * b).raw, expected)

  property("division matches exact BigInt reference"):
    forAll(genCoordFixed, genNonZeroSmallFixed): (a: Fixed, b: Fixed) =>
      val expected: Long = ((BigInt(a.raw) << FractionalBits) / BigInt(b.raw)).toLong
      assertEquals((a / b).raw, expected)

  property("sqrt satisfies exact fixed-point floor invariant"):
    forAll(genNonNegativeFixed)(assertSqrtFloorInvariant)

  property("sqrt satisfies exact floor invariant across full 64-bit range"):
    forAll(genFullRangeNonNegativeFixed)(assertSqrtFloorInvariant)

end FixedSuite
