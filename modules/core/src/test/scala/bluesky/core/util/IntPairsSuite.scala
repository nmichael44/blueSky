package bluesky.core.util

import munit.FunSuite

final class IntPairsSuite extends FunSuite:
  test("empty, single, builder, and foreach preserve order and equality"):
    assert(IntPairs.empty[String].isEmpty)
    assertEquals(IntPairs.empty[String].size, 0)

    val s: IntPairs[String] = IntPairs.single(42, "hello")
    assertEquals(s.size, 1)
    val b: IntPairs.Builder[String] = IntPairs.newBuilder[String]
    b.add(42, "hello")
    assertEquals(b.result(), s)
    assertEquals(b.result().hashCode(), s.hashCode())

    val built: IntPairs.Builder[String] = IntPairs.newBuilder[String]
    built.add(10, "a")
    built.add(200, "b")
    built.add(500, "c")
    val pairs: IntPairs[String] = built.result()
    val collected = Vector.newBuilder[(Int, String)]
    pairs.foreach((k, v) => collected += (k -> v))
    assertEquals(collected.result(), Vector(10 -> "a", 200 -> "b", 500 -> "c"))

  test("concat short-circuits on 0 or 1 non-empty batch and merges multiple in order"):
    assert(IntPairs.concat(Vector.empty[IntPairs[String]]).isEmpty)
    assert(IntPairs.concat(Vector(IntPairs.empty[String], IntPairs.empty[String])).isEmpty)

    val single: IntPairs[String] = IntPairs.single(5, "only")
    val mergedSingle: IntPairs[String] = IntPairs.concat(Vector(IntPairs.empty[String], single, IntPairs.empty[String]))
    assert(mergedSingle eq single)

    val p1: IntPairs[String] = IntPairs.from(Vector(1 -> "a", 2 -> "b"))
    val p2: IntPairs[String] = IntPairs.from(Vector(300 -> "c"))
    val p3: IntPairs[String] = IntPairs.from(Vector(400 -> "d", 500 -> "e"))
    val merged: IntPairs[String] = IntPairs.concat(Vector(p1, IntPairs.empty[String], p2, p3))
    val collected = Vector.newBuilder[(Int, String)]
    merged.foreach((k, v) => collected += (k -> v))
    assertEquals(collected.result(), Vector(1 -> "a", 2 -> "b", 300 -> "c", 400 -> "d", 500 -> "e"))

  test("valueAt returns the value of each key, and isSorted accepts repeated but not descending keys"):
    val pairs: IntPairs[String] = IntPairs.from(Vector(1 -> "a", 5 -> "b", 5 -> "c", 9 -> "d"))
    assertEquals(Vector(0, 1, 2, 3).map(pairs.valueAt), Vector("a", "b", "c", "d"))
    assert(pairs.isSorted)
    assert(IntPairs.empty[String].isSorted)
    assert(IntPairs.single(3, "a").isSorted)
    assert(!IntPairs.from(Vector(1 -> "a", 5 -> "b", 4 -> "c")).isSorted)
end IntPairsSuite
