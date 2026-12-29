package bluesky.core.sim

import bluesky.core.model.EntityBase
import scala.collection.immutable.IntMap

/** Immutable, zero-boxing slice of entities partitioned in ascending `EntityId` order.
  *
  * Multiple shards share the same backing unboxed `ids: IArray[Int]` and `bases: IArray[EntityBase]` arrays with
  * disjoint `[from, until)` bounds, so sharding performs zero per-shard copying and shard workers avoid both
  * `Integer` boxing and redundant `IntMap.get` lookups.
  */
final class EntityShard private (
  val ids: IArray[Int],
  val bases: IArray[EntityBase],
  val from: Int,
  val until: Int,
):
  def isEmpty: Boolean = from >= until
  def size: Int = until - from

  inline def foreach(inline f: (Int, EntityBase) => Unit): Unit =
    var i: Int = from
    val limit: Int = until
    val rawIds: IArray[Int] = ids
    val rawBases: IArray[EntityBase] = bases
    while i < limit do
      f(rawIds(i), rawBases(i))
      i += 1
  end foreach
end EntityShard

object EntityShard:
  private inline val MinShardSize = 1

  val Empty: EntityShard = new EntityShard(IArray.emptyIntIArray, IArray.empty[EntityBase], 0, 0)

  /** Collects all entries of `entities` in ascending key order into a single shard. */
  def allOf(entities: IntMap[EntityBase]): EntityShard =
    val n: Int = entities.size
    if n == 0 then Empty
    else
      val (ids, bases) = snapshot(entities, n)
      new EntityShard(ids, bases, 0, n)
  end allOf

  /** Partitions `entities` into contiguous zero-copy shards of at most `shardSize` entries in ascending key order. */
  def shardsOf(entities: IntMap[EntityBase], shardSize: Int): Vector[EntityShard] =
    require(shardSize >= MinShardSize, s"shardSize must be >= $MinShardSize, got $shardSize")
    val n: Int = entities.size
    if n == 0 then Vector.empty
    else
      val (ids, bases) = snapshot(entities, n)
      val shardCount: Int = (n + shardSize - 1) / shardSize
      val builder = Vector.newBuilder[EntityShard]
      builder.sizeHint(shardCount)
      var start: Int = 0
      while start < n do
        val endIdx: Int = math.min(start + shardSize, n)
        builder += new EntityShard(ids, bases, start, endIdx)
        start = endIdx
      builder.result()
  end shardsOf

  private def snapshot(entities: IntMap[EntityBase], n: Int): (IArray[Int], IArray[EntityBase]) =
    val rawIds: Array[Int] = new Array[Int](n)
    val rawBases: Array[EntityBase] = new Array[EntityBase](n)
    var idx: Int = 0
    entities.foreachEntry: (rawId, base) =>
      rawIds(idx) = rawId
      rawBases(idx) = base
      idx += 1
    (IArray.unsafeFromArray(rawIds), IArray.unsafeFromArray(rawBases))
  end snapshot
end EntityShard
