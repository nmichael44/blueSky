package bluesky.core.model

import munit.ScalaCheckSuite
import org.scalacheck.Gen
import org.scalacheck.Prop.*

final class SortedVectorSuite extends ScalaCheckSuite:

  private inline val MaxPropVectorSize = 96
  private inline val SmallValueBound = 64

  private val genIntValue: Gen[Int] =
    Gen.oneOf(Gen.choose(Int.MinValue, Int.MaxValue), Gen.choose(-SmallValueBound, SmallValueBound))

  private val genIntVector: Gen[Vector[Int]] =
    for
      size <- Gen.choose(0, MaxPropVectorSize)
      elems <- Gen.containerOfN[Vector, Int](size, genIntValue)
    yield elems

  test("empty returns an empty SortedVector"):
    val empty: SortedVector[Int] = SortedVector.empty
    assert(empty.isEmpty)
    assertEquals(empty.size, 0)
    assertEquals(empty.toVector, Vector.empty)
    assert(!empty.contains(0))
    assertEquals(empty, SortedVector.fromSorted(Vector.empty[Int]))

  test("fromSorted accepts empty, single-element, strictly ascending, and duplicate-adjacent vectors"):
    val empty: SortedVector[Int] = SortedVector.fromSorted(Vector.empty)
    assert(empty.isEmpty)
    assertEquals(empty.size, 0)
    assert(!empty.contains(0))

    val single: SortedVector[Int] = SortedVector.fromSorted(Vector(42))
    assertEquals(single.toVector, Vector(42))
    assert(single.contains(42))
    assert(!single.contains(41))
    assert(!single.contains(43))

    val sorted: SortedVector[Int] = SortedVector.fromSorted(Vector(1, 3, 3, 7, 12))
    assertEquals(sorted.size, 5)
    Vector(1, 3, 7, 12).foreach(v => assert(sorted.contains(v), s"Expected $v to be found"))
    Vector(0, 2, 4, 11, 13).foreach(v => assert(!sorted.contains(v), s"Expected $v not to be found"))

  test("fromSorted rejects unsorted vectors"):
    intercept[IllegalArgumentException]:
      SortedVector.fromSorted(Vector(1, 5, 3))

    intercept[IllegalArgumentException]:
      SortedVector.fromSorted(Vector(10, 0))

  test("from sorts unsorted vectors and supports binary search"):
    val sorted: SortedVector[Int] = SortedVector.from(Vector(9, 2, 5, 2, 1))
    assertEquals(sorted.toVector, Vector(1, 2, 2, 5, 9))
    assert(sorted.contains(1))
    assert(sorted.contains(2))
    assert(sorted.contains(9))
    assert(!sorted.contains(4))

  property("from and contains match Vector membership across arbitrary sizes and Int bounds"):
    forAll(genIntVector, genIntValue): (xs: Vector[Int], probe: Int) =>
      val sorted: SortedVector[Int] = SortedVector.from(xs)
      val roundTripped: SortedVector[Int] = SortedVector.fromSorted(sorted.toVector)
      assertEquals(roundTripped, sorted)
      assertEquals(sorted.contains(probe), xs.contains(probe))
      xs.forall(sorted.contains)

end SortedVectorSuite
