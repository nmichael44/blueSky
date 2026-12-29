package bluesky.core.util

import bluesky.core.math.HashCodes.HashPrime
import scala.collection.mutable

/** Immutable, zero-boxing sequence of `(Int, A)` pairs stored as parallel `IArray[Int]` and `IArray[AnyRef]`. */
final class IntPairs[+A] private (
  val keys: IArray[Int],
  val rawValues: IArray[AnyRef],
):
  def isEmpty: Boolean = keys.isEmpty
  def nonEmpty: Boolean = keys.nonEmpty
  def size: Int = keys.length

  def valueAt(index: Int): A = rawValues(index).asInstanceOf[A]

  /** Whether the keys never go down. The same key may repeat. */
  def isSorted: Boolean =
    var i: Int = 1
    while i < keys.length && keys(i - 1) <= keys(i) do i += 1
    i >= keys.length
  end isSorted

  inline def foreach(inline f: (Int, A) => Unit): Unit =
    var i: Int = 0
    val len: Int = keys.length
    val ks: IArray[Int] = keys
    val vs: IArray[AnyRef] = rawValues
    while i < len do
      f(ks(i), vs(i).asInstanceOf[A])
      i += 1
  end foreach

  private[util] def copyInto(destKeys: Array[Int], destValues: Array[AnyRef], offset: Int): Unit =
    val len: Int = keys.length
    if len > 0 then
      System.arraycopy(keys, 0, destKeys, offset, len)
      System.arraycopy(rawValues, 0, destValues, offset, len)
  end copyInto

  override def equals(other: Any): Boolean =
    other match
      case that: IntPairs[?] =>
        keys.sameElements(that.keys) && rawValues.sameElements(that.rawValues)
      case _ => false
  end equals

  override def hashCode(): Int =
    var h: Int = keys.length
    var i: Int = 0
    while i < keys.length do
      h = h * HashPrime + keys(i)
      h = h * HashPrime + rawValues(i).hashCode()
      i += 1
    h
  end hashCode
end IntPairs

object IntPairs:
  private val EmptyInstance: IntPairs[Nothing] =
    new IntPairs[Nothing](IArray.emptyIntIArray, IArray.emptyObjectIArray)

  given [A](using CanEqual[A, A]): CanEqual[IntPairs[A], IntPairs[A]] = CanEqual.derived

  def empty[A]: IntPairs[A] = EmptyInstance

  def single[A <: AnyRef](key: Int, value: A): IntPairs[A] =
    val ks: Array[Int] = Array(key)
    val vs: Array[AnyRef] = Array(value)
    new IntPairs[A](IArray.unsafeFromArray(ks), IArray.unsafeFromArray(vs))
  end single

  def from[A <: AnyRef](entries: IterableOnce[(Int, A)]): IntPairs[A] =
    val b: Builder[A] = newBuilder[A]
    entries.iterator.foreach((k, v) => b.add(k, v))
    b.result()
  end from

  def newBuilder[A <: AnyRef]: Builder[A] = new Builder[A]

  /** Concatenates ordered `batches` into a single `IntPairs`, short-circuiting with zero copy for 0 or 1 non-empty. */
  def concat[A](batches: Vector[IntPairs[A]]): IntPairs[A] =
    var total: Int = 0
    var nonEmptyCount: Int = 0
    var singleNonEmpty: IntPairs[A] | Null = null
    batches.foreach: batch =>
      val n: Int = batch.size
      if n > 0 then
        total += n
        nonEmptyCount += 1
        singleNonEmpty = batch
    if nonEmptyCount == 0 then empty[A]
    else if nonEmptyCount == 1 then singleNonEmpty.nn
    else
      val mergedKeys: Array[Int] = new Array[Int](total)
      val mergedValues: Array[AnyRef] = new Array[AnyRef](total)
      var offset: Int = 0
      batches.foreach: batch =>
        if batch.nonEmpty then
          batch.copyInto(mergedKeys, mergedValues, offset)
          offset += batch.size
      new IntPairs[A](IArray.unsafeFromArray(mergedKeys), IArray.unsafeFromArray(mergedValues))
  end concat

  final class Builder[A <: AnyRef]:
    private val keyBuf: mutable.ArrayBuilder.ofInt = new mutable.ArrayBuilder.ofInt
    private val valBuf: mutable.ArrayBuilder.ofRef[AnyRef] = new mutable.ArrayBuilder.ofRef[AnyRef]

    def add(key: Int, value: A): Unit =
      keyBuf += key
      valBuf += value
    end add

    def result(): IntPairs[A] =
      val ks: Array[Int] = keyBuf.result()
      if ks.isEmpty then empty[A]
      else new IntPairs[A](IArray.unsafeFromArray(ks), IArray.unsafeFromArray(valBuf.result()))
    end result
  end Builder
end IntPairs
