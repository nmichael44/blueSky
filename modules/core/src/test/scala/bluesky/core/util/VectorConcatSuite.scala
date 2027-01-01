package bluesky.core.util

import munit.ScalaCheckSuite
import org.scalacheck.Gen
import org.scalacheck.Prop.*

final class VectorConcatSuite extends ScalaCheckSuite:

  private inline val MaxPropVectorSize = 48
  private inline val MinPropElement = -1000
  private inline val MaxPropElement = 1000
  private inline val SlotValueMultiplier = 10
  private inline val LeafBoundarySize = 32
  private inline val Level2BoundarySize = 1025
  private inline val DominantVectorSize = 256

  private val genSmallVector: Gen[Vector[Int]] =
    Gen.frequency(
      3 -> Gen.const(Vector.empty[Int]),
      7 ->
        (for
          size <- Gen.choose(1, MaxPropVectorSize)
          elems <- Gen.containerOfN[Vector, Int](size, Gen.choose(MinPropElement, MaxPropElement))
        yield elems),
    )

  private def slotVector(slotIndex: Int, mask: Int): Vector[Int] =
    if (mask & (1 << slotIndex)) == 0 then Vector.empty
    else
      val base: Int = (slotIndex + 1) * SlotValueMultiplier
      Vector(base + 1, base + 2)
  end slotVector

  private def verifyExhaustiveMasks(arity: Int)(invoke: Array[Vector[Int]] => Vector[Int]): Unit =
    val totalMasks: Int = 1 << arity
    val inputs: Array[Vector[Int]] = new Array[Vector[Int]](arity)
    var mask: Int = 0
    while mask < totalMasks do
      val expectedBuilder: Vector[Int] =
        var acc: Vector[Int] = Vector.empty
        var i: Int = 0
        while i < arity do
          val v: Vector[Int] = slotVector(i, mask)
          inputs(i) = v
          acc = acc ++ v
          i += 1
        acc

      val actual: Vector[Int] = invoke(inputs)
      assertEquals(actual, expectedBuilder, s"arity=$arity mask=${mask.toBinaryString}")

      val nonEmptyCount: Int = Integer.bitCount(mask)
      if nonEmptyCount == 0 then
        assert(actual.isEmpty, s"arity=$arity mask=0 should be empty")
      else if nonEmptyCount == 1 then
        val singleSlot: Int = Integer.numberOfTrailingZeros(mask)
        assert(
          actual eq inputs(singleSlot),
          s"arity=$arity mask=${mask.toBinaryString} should preserve single non-empty reference",
        )
      mask += 1
  end verifyExhaustiveMasks

  test("concat(2) covers all 4 empty/non-empty combinations and reference preservation"):
    verifyExhaustiveMasks(2)(a => VectorConcat.concat(a(0), a(1)))

  test("concat(3) covers all 8 empty/non-empty combinations and reference preservation"):
    verifyExhaustiveMasks(3)(a => VectorConcat.concat(a(0), a(1), a(2)))

  test("concat(4) covers all 16 empty/non-empty combinations and reference preservation"):
    verifyExhaustiveMasks(4)(a => VectorConcat.concat(a(0), a(1), a(2), a(3)))

  test("concat(5) covers all 32 empty/non-empty combinations and reference preservation"):
    verifyExhaustiveMasks(5)(a => VectorConcat.concat(a(0), a(1), a(2), a(3), a(4)))

  test("concat(6) covers all 64 empty/non-empty combinations and reference preservation"):
    verifyExhaustiveMasks(6)(a => VectorConcat.concat(a(0), a(1), a(2), a(3), a(4), a(5)))

  test("concat(7) covers all 128 empty/non-empty combinations and reference preservation"):
    verifyExhaustiveMasks(7)(a => VectorConcat.concat(a(0), a(1), a(2), a(3), a(4), a(5), a(6)))

  test("concat(8) covers all 256 empty/non-empty combinations and reference preservation"):
    verifyExhaustiveMasks(8)(a => VectorConcat.concat(a(0), a(1), a(2), a(3), a(4), a(5), a(6), a(7)))

  test("concat(2..8) preserves exact order across Vector radix boundaries (1, 32, 33, 256, 1025)"):
    val v1: Vector[Int] = Vector(1)
    val v2: Vector[Int] = Vector.tabulate(LeafBoundarySize)(i => 100 + i)
    val v3: Vector[Int] = Vector.tabulate(LeafBoundarySize + 1)(i => 200 + i)
    val v4: Vector[Int] = Vector.tabulate(DominantVectorSize)(i => 1000 + i)
    val v5: Vector[Int] = Vector.tabulate(Level2BoundarySize)(i => 10000 + i)
    val v6: Vector[Int] = Vector(20001, 20002)
    val v7: Vector[Int] = Vector.tabulate(LeafBoundarySize)(i => 30000 + i)
    val v8: Vector[Int] = Vector.tabulate(DominantVectorSize)(i => 40000 + i)

    assertEquals(VectorConcat.concat(v1, v5), v1 ++ v5)
    assertEquals(VectorConcat.concat(v5, v1), v5 ++ v1)
    assertEquals(VectorConcat.concat(v1, v4, v5), v1 ++ v4 ++ v5)
    assertEquals(VectorConcat.concat(v1, v2, v3, v4), v1 ++ v2 ++ v3 ++ v4)
    assertEquals(VectorConcat.concat(v1, v2, v3, v4, v5), v1 ++ v2 ++ v3 ++ v4 ++ v5)
    assertEquals(VectorConcat.concat(v1, v2, v3, v4, v5, v6), v1 ++ v2 ++ v3 ++ v4 ++ v5 ++ v6)
    assertEquals(VectorConcat.concat(v1, v2, v3, v4, v5, v6, v7), v1 ++ v2 ++ v3 ++ v4 ++ v5 ++ v6 ++ v7)
    assertEquals(
      VectorConcat.concat(v1, v2, v3, v4, v5, v6, v7, v8),
      v1 ++ v2 ++ v3 ++ v4 ++ v5 ++ v6 ++ v7 ++ v8,
    )

  property("concat(2) matches pairwise ++"):
    forAll(genSmallVector, genSmallVector): (v1, v2) =>
      assertEquals(VectorConcat.concat(v1, v2), v1 ++ v2)

  property("concat(3) matches pairwise ++"):
    forAll(genSmallVector, genSmallVector, genSmallVector): (v1, v2, v3) =>
      assertEquals(VectorConcat.concat(v1, v2, v3), v1 ++ v2 ++ v3)

  property("concat(4) matches pairwise ++"):
    forAll(genSmallVector, genSmallVector, genSmallVector, genSmallVector): (v1, v2, v3, v4) =>
      assertEquals(VectorConcat.concat(v1, v2, v3, v4), v1 ++ v2 ++ v3 ++ v4)

  property("concat(5) matches pairwise ++"):
    forAll(genSmallVector, genSmallVector, genSmallVector, genSmallVector, genSmallVector): (v1, v2, v3, v4, v5) =>
      assertEquals(VectorConcat.concat(v1, v2, v3, v4, v5), v1 ++ v2 ++ v3 ++ v4 ++ v5)

  property("concat(6) matches pairwise ++"):
    forAll(
      genSmallVector,
      genSmallVector,
      genSmallVector,
      genSmallVector,
      genSmallVector,
      genSmallVector,
    ): (v1, v2, v3, v4, v5, v6) =>
      assertEquals(VectorConcat.concat(v1, v2, v3, v4, v5, v6), v1 ++ v2 ++ v3 ++ v4 ++ v5 ++ v6)

  property("concat(7) matches pairwise ++"):
    forAll(
      genSmallVector,
      genSmallVector,
      genSmallVector,
      genSmallVector,
      genSmallVector,
      genSmallVector,
      genSmallVector,
    ): (v1, v2, v3, v4, v5, v6, v7) =>
      assertEquals(VectorConcat.concat(v1, v2, v3, v4, v5, v6, v7), v1 ++ v2 ++ v3 ++ v4 ++ v5 ++ v6 ++ v7)

  property("concat(8) matches pairwise ++"):
    forAll(
      genSmallVector,
      genSmallVector,
      genSmallVector,
      genSmallVector,
      genSmallVector,
      genSmallVector,
      genSmallVector,
      genSmallVector,
    ): (v1, v2, v3, v4, v5, v6, v7, v8) =>
      assertEquals(
        VectorConcat.concat(v1, v2, v3, v4, v5, v6, v7, v8),
        v1 ++ v2 ++ v3 ++ v4 ++ v5 ++ v6 ++ v7 ++ v8,
      )

end VectorConcatSuite
