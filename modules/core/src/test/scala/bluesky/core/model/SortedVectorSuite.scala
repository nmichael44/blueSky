package bluesky.core.model

import munit.FunSuite

final class SortedVectorSuite extends FunSuite:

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

end SortedVectorSuite
