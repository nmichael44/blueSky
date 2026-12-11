package bluesky.core.model

import munit.FunSuite

final class IdsSuite extends FunSuite:

  test("EntityId increments monotonically and orders by value"):
    val first: EntityId = EntityId.First
    val second: EntityId = first.next
    assertEquals(first.value, 1)
    assertEquals(second.value, 2)
    assert(summon[Ordering[EntityId]].lt(first, second))

  test("PlayerId distinguishes neutral from active players"):
    assert(PlayerId.Neutral.isNeutral)
    assert(!PlayerId(1).isNeutral)
    assertEquals(PlayerId(2).value, 2)

  test("Tick advances and compares deterministically"):
    val t0: Tick = Tick.Zero
    val t1: Tick = t0.next
    val t5: Tick = t0 + 5L
    assertEquals(t1.value, 1L)
    assertEquals(t5 - t1, 4L)
    assert(t0 < t1)
    assert(t5 >= t1)
    assert(t5 > t0)

end IdsSuite
