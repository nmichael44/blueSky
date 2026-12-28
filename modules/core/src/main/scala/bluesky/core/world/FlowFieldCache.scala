package bluesky.core.world

import bluesky.core.util.SortedVector
import scala.collection.immutable.{ BitSet, IntMap }

/** Pure immutable memoization cache of one player's computed `FlowField`s, keyed by packed goal tile index.
  *
  * All entries avoid the same `blocked` tiles, and the `held` ones where possible, so they are only valid while the
  * player knows of exactly these (`forTiles`). Bounded to `MaxEntries` with deterministic eviction of oldest
  * inactive entries.
  * An entry also depends on the building that covers its goal (`FlowField.building`), so callers have to check that it
  * is still the same one. Excluded from `StateHash` because every cached entry is a pure function of
  * `(StaticMap, blocked, held, goal, building)`.
  */
final case class FlowFieldCache(
  blocked: BitSet,
  held: BitSet,
  fields: IntMap[FlowField],
  insertedTicks: IntMap[Long],
) derives CanEqual:
  import FlowFieldCache.*

  def size: Int = fields.size
  def isEmpty: Boolean = fields.isEmpty

  def get(goalKey: Int): Option[FlowField] = fields.get(goalKey)

  /** This cache if its entries avoid exactly these tiles, otherwise an empty one for them. */
  def forTiles(currentBlocked: BitSet, currentHeld: BitSet): FlowFieldCache =
    if blocked == currentBlocked && held == currentHeld then this
    else FlowFieldCache(currentBlocked, currentHeld, IntMap.empty, IntMap.empty)
  end forTiles

  /** Stores newly computed flow fields that avoid the same tiles, dropping excess entries. */
  def putAll(
    currentTick: Long,
    computed: Vector[FlowField],
    activeGoalKeys: SortedVector[Int],
    map: StaticMap,
  ): FlowFieldCache =
    if computed.isEmpty then this
    else
      var updatedFields: IntMap[FlowField] = fields
      var updatedTicks: IntMap[Long] = insertedTicks
      computed.foreach: field =>
        val key: Int = map.indexOf(field.goal.x, field.goal.y)
        updatedFields = updatedFields.updated(key, field)
        updatedTicks = updatedTicks.updated(key, currentTick)

      if updatedFields.size <= MaxEntries then FlowFieldCache(blocked, held, updatedFields, updatedTicks)
      else evictExcess(updatedFields, updatedTicks, activeGoalKeys)
  end putAll

  private def evictExcess(
    allFields: IntMap[FlowField],
    allTicks: IntMap[Long],
    activeGoalKeys: SortedVector[Int],
  ): FlowFieldCache =
    val excess: Int = allFields.size - MaxEntries
    val evictCandidates: Vector[Int] =
      allFields.keysIterator
        .filterNot(activeGoalKeys.contains)
        .toVector
        .sortBy(key => (allTicks.getOrElse(key, DefaultTick), key))
        .take(excess)

    var prunedFields: IntMap[FlowField] = allFields
    var prunedTicks: IntMap[Long] = allTicks
    evictCandidates.foreach: key =>
      prunedFields = prunedFields - key
      prunedTicks = prunedTicks - key

    FlowFieldCache(blocked, held, prunedFields, prunedTicks)
  end evictExcess

end FlowFieldCache

object FlowFieldCache:
  inline val MaxEntries = 64
  private inline val DefaultTick = 0L

  val Empty: FlowFieldCache = FlowFieldCache(
    blocked = BitSet.empty,
    held = BitSet.empty,
    fields = IntMap.empty,
    insertedTicks = IntMap.empty,
  )
end FlowFieldCache
