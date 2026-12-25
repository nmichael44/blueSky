package bluesky.core.world

import scala.annotation.tailrec
import scala.collection.immutable.{BitSet, IntMap}

/** Pure immutable memoization cache of one player's computed `FlowField`s,
  * keyed by packed goal tile index.
  *
  * All entries avoid the same `blocked` tiles, so they are only valid while the
  * player knows of exactly these (`forBlocked`). Bounded to `MaxEntries` with
  * deterministic eviction of oldest inactive entries. An entry also depends on
  * the building that covers its goal (`FlowField.building`), so callers have to
  * check that it is still the same one. Excluded from `StateHash` because every
  * cached entry is a pure function of `(StaticMap, blocked, goal, building)`.
  */
final case class FlowFieldCache(
    blocked: BitSet,
    fields: IntMap[FlowField],
    insertedTicks: IntMap[Long]
) derives CanEqual:
  import FlowFieldCache.*

  def size: Int = fields.size
  def isEmpty: Boolean = fields.isEmpty

  def get(goalKey: Int): Option[FlowField] = fields.get(goalKey)

  /** This cache if its entries avoid exactly the `current` tiles, otherwise an
    * empty one for them.
    */
  def forBlocked(current: BitSet): FlowFieldCache =
    if blocked == current then this
    else FlowFieldCache(current, IntMap.empty, IntMap.empty)
  end forBlocked

  /** Stores newly computed flow fields that avoid `blocked`, dropping excess
    * entries.
    *
    * `activeGoalKeys` must be sorted in ascending order (as produced by
    * `MovementPhase.finishRoutes`) so eviction can binary-search it directly
    * without copying or sorting.
    */
  def putAll(
      currentTick: Long,
      computed: Vector[FlowField],
      activeGoalKeys: Vector[Int],
      map: StaticMap
  ): FlowFieldCache =
    if computed.isEmpty then this
    else
      var updatedFields: IntMap[FlowField] = fields
      var updatedTicks: IntMap[Long] = insertedTicks
      computed.foreach: field =>
        val key: Int = map.indexOf(field.goal.x, field.goal.y)
        updatedFields = updatedFields.updated(key, field)
        updatedTicks = updatedTicks.updated(key, currentTick)

      if updatedFields.size <= MaxEntries then
        FlowFieldCache(blocked, updatedFields, updatedTicks)
      else evictExcess(updatedFields, updatedTicks, activeGoalKeys)
  end putAll

  private def evictExcess(
      allFields: IntMap[FlowField],
      allTicks: IntMap[Long],
      activeGoalKeys: Vector[Int]
  ): FlowFieldCache =
    // `activeGoalKeys` is required to be sorted ascending by callers (see `putAll`).
    activeGoalKeys.search()
    val lastActiveIdx: Int = activeGoalKeys.length - 1
    val excess: Int = allFields.size - MaxEntries
    val evictCandidates: Vector[Int] =
      allFields.keysIterator
        .filterNot(containsSorted(activeGoalKeys, _, 0, lastActiveIdx))
        .toVector
        .sortBy(key => (allTicks.getOrElse(key, DefaultTick), key))
        .take(excess)

    var prunedFields: IntMap[FlowField] = allFields
    var prunedTicks: IntMap[Long] = allTicks
    evictCandidates.foreach: key =>
      prunedFields = prunedFields - key
      prunedTicks = prunedTicks - key

    FlowFieldCache(blocked, prunedFields, prunedTicks)
  end evictExcess

end FlowFieldCache

object FlowFieldCache:
  inline val MaxEntries = 64
  private inline val DefaultTick = 0L

  val Empty: FlowFieldCache = FlowFieldCache(
    blocked = BitSet.empty,
    fields = IntMap.empty,
    insertedTicks = IntMap.empty
  )

  @tailrec
  private def containsSorted(
      sorted: Vector[Int],
      target: Int,
      low: Int,
      high: Int
  ): Boolean =
    if low > high then false
    else
      val mid: Int = (low + high) >>> 1
      val value: Int = sorted(mid)
      if value < target then containsSorted(sorted, target, mid + 1, high)
      else if value > target then containsSorted(sorted, target, low, mid - 1)
      else true
  end containsSorted
end FlowFieldCache
