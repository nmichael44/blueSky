package bluesky.core.util

import bluesky.core.util.IntMapOps.*
import munit.FunSuite
import scala.collection.immutable.IntMap

final class IntMapOpsSuite extends FunSuite:
  test("hasKey matches contains on empty, reference-valued, and primitive-valued IntMaps"):
    val emptyMap: IntMap[String] = IntMap.empty
    assert(!emptyMap.hasKey(0))
    assert(!emptyMap.hasKey(500))

    val refMap: IntMap[String] = IntMap(1 -> "a", 200 -> "b", 1000 -> "c")
    assert(refMap.hasKey(1))
    assert(refMap.hasKey(200))
    assert(refMap.hasKey(1000))
    assert(!refMap.hasKey(2))
    assert(!refMap.hasKey(999))

    val intValMap: IntMap[Int] = IntMap(10 -> 0, 500 -> 42)
    assert(intValMap.hasKey(10))
    assert(intValMap.hasKey(500))
    assert(!intValMap.hasKey(0))
    assert(!intValMap.hasKey(42))

  test("getOrNull returns stored reference or null without boxing"):
    val emptyMap: IntMap[String] = IntMap.empty
    assert(emptyMap.getOrNull(1) eq null)

    val refMap: IntMap[String] = IntMap(7 -> "hello", 300 -> "world")
    assertEquals(refMap.getOrNull(7), "hello")
    assertEquals(refMap.getOrNull(300), "world")
    assert(refMap.getOrNull(8) eq null)
end IntMapOpsSuite
