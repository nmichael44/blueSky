package bluesky.core.util

import scala.collection.immutable.IntMap

/** Zero-boxing lookup helpers for `IntMap`.
  *
  * `IntMap.contains` inherits `Map.contains(K)` taking `Object` and boxes its `Int` key, while `IntMap.get`
  * allocates `Some` on every hit. `IntMap.getOrElse(key: Int, ...)` takes a primitive `Int` and returns the
  * stored value directly without boxing or `Option` allocation.
  */
object IntMapOps:
  private val AbsentSentinel: AnyRef = new AnyRef

  extension [V](map: IntMap[V])
    /** Returns `true` iff `key` is present in `map`, without boxing `key` or allocating `Some`. */
    inline def hasKey(key: Int): Boolean =
      map.nonEmpty && (map.asInstanceOf[IntMap[AnyRef]].getOrElse(key, AbsentSentinel) ne AbsentSentinel)

    /** Returns the value for `key`, or `null` if absent, without allocating `Some`. */
    inline def getOrNull(key: Int)(using V <:< AnyRef): V | Null =
      if map.isEmpty then null
      else map.getOrElse(key, null)
  end extension
end IntMapOps
