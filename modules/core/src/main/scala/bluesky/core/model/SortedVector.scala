package bluesky.core.model

import scala.annotation.tailrec

/** Zero-overhead wrapper around a `Vector[A]` guaranteed to be sorted in non-decreasing order.
  *
  * Because this opaque type does not store the `Ordering[A]` instance used to construct it, callers must pass a
  * consistent `Ordering[A]` to `from`/`fromSorted` and `contains`.
  */
opaque type SortedVector[A] = Vector[A]

object SortedVector:
  def empty[A]: SortedVector[A] = Vector.empty

  /** Sorts `values` into a `SortedVector`. */
  def from[A: Ordering](values: Vector[A]): SortedVector[A] = values.sorted

  /** Wraps an already-sorted `Vector` in `O(n)` time with zero copying, throwing if any adjacent pair is out of
    * order.
    */
  def fromSorted[A: { Ordering as ord }](values: Vector[A]): SortedVector[A] =
    if values.nonEmpty then
      var prev: A = values(0)
      var i: Int = 1
      while i < values.length do
        val curr: A = values(i)
        if !ord.lteq(prev, curr) then
          throw IllegalArgumentException(
            s"Expected sorted vector, but element at ${i - 1} ($prev) > element at $i ($curr)",
          )
        prev = curr
        i += 1
    values
  end fromSorted

  given [A](using CanEqual[A, A]): CanEqual[SortedVector[A], SortedVector[A]] = CanEqual.derived

  extension [A](sorted: SortedVector[A])
    def size: Int = sorted.size
    def isEmpty: Boolean = sorted.isEmpty
    def toVector: Vector[A] = sorted
  end extension

  extension [A: { Ordering as ord }](sorted: SortedVector[A])
    def contains(target: A): Boolean =
      containsInRange(sorted, target, 0, sorted.length - 1)
    end contains
  end extension

  @tailrec
  private def containsInRange[A: { Ordering as ord }](
    sorted: Vector[A],
    target: A,
    low: Int,
    high: Int,
  ): Boolean =
    if low > high then false
    else
      val mid: Int = (low + high) >>> 1
      val cmp: Int = ord.compare(sorted(mid), target)
      if cmp < 0 then containsInRange(sorted, target, mid + 1, high)
      else if cmp > 0 then containsInRange(sorted, target, low, mid - 1)
      else true
  end containsInRange
end SortedVector
