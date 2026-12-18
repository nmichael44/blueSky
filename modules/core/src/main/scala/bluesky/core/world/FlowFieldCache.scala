package bluesky.core.world

import bluesky.core.model.TileCoord
import scala.collection.immutable.{ BitSet, IntMap }

/** Pure immutable memoization cache of computed `FlowField`s keyed by packed goal tile index.
  *
  * Automatically invalidated whenever `GameState.obstacleVersion` advances (building placed or destroyed),
  * and bounded to `MaxEntries` with deterministic eviction of oldest inactive entries.
  * Excluded from `StateHash` because every cached entry is a pure function of `(StaticMap, dynamicBlocked, goal)`.
  */
final case class FlowFieldCache(
  obstacleVersion: Int,
  fields: IntMap[FlowField],
  insertedTicks: IntMap[Long],
) derives CanEqual:
  import FlowFieldCache.*

  def size: Int = fields.size
  def isEmpty: Boolean = fields.isEmpty

  def get(goalKey: Int, currentObstacleVersion: Int): Option[FlowField] =
    if obstacleVersion == currentObstacleVersion then fields.get(goalKey)
    else None
  end get

  /** Stores newly computed flow fields for `currentObstacleVersion`, dropping stale versions and excess entries. */
  def putAll(
    currentObstacleVersion: Int,
    currentTick: Long,
    computed: Vector[(TileCoord, FlowField)],
    activeGoalKeys: Vector[Int],
    map: StaticMap,
  ): FlowFieldCache =
    if computed.isEmpty && obstacleVersion == currentObstacleVersion then this
    else
      val baseFields: IntMap[FlowField] =
        if obstacleVersion == currentObstacleVersion then fields else IntMap.empty
      val baseTicks: IntMap[Long] =
        if obstacleVersion == currentObstacleVersion then insertedTicks else IntMap.empty

      var updatedFields: IntMap[FlowField] = baseFields
      var updatedTicks: IntMap[Long] = baseTicks
      computed.foreach: (goal, field) =>
        val key: Int = map.indexOf(goal.x, goal.y)
        updatedFields = updatedFields.updated(key, field)
        updatedTicks = updatedTicks.updated(key, currentTick)

      if updatedFields.size <= MaxEntries then
        FlowFieldCache(currentObstacleVersion, updatedFields, updatedTicks)
      else
        evictExcess(currentObstacleVersion, updatedFields, updatedTicks, activeGoalKeys)
  end putAll

  private def evictExcess(
    version: Int,
    allFields: IntMap[FlowField],
    allTicks: IntMap[Long],
    activeGoalKeys: Vector[Int],
  ): FlowFieldCache =
    val activeSet: BitSet = activeGoalKeys.foldLeft(BitSet.empty)(_ + _)
    val excess: Int = allFields.size - MaxEntries
    val evictCandidates: Vector[Int] =
      allFields.keysIterator
        .filterNot(activeSet.contains)
        .toVector
        .sortBy(key => (allTicks.getOrElse(key, DefaultTick), key))
        .take(excess)

    var prunedFields: IntMap[FlowField] = allFields
    var prunedTicks: IntMap[Long] = allTicks
    evictCandidates.foreach: key =>
      prunedFields = prunedFields - key
      prunedTicks = prunedTicks - key

    FlowFieldCache(version, prunedFields, prunedTicks)
  end evictExcess

end FlowFieldCache

object FlowFieldCache:
  inline val MaxEntries = 64
  private inline val InitialObstacleVersion = -1
  private inline val DefaultTick = 0L

  val Empty: FlowFieldCache = FlowFieldCache(
    obstacleVersion = InitialObstacleVersion,
    fields = IntMap.empty,
    insertedTicks = IntMap.empty,
  )
end FlowFieldCache
