package bluesky.core.sim

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.*
import bluesky.core.scenario.StandardUnits
import munit.FunSuite
import scala.collection.immutable.IntMap

final class EntityShardSuite extends FunSuite:
  private val marineSpec: UnitSpec = StandardUnits.Specs(UnitKinds.Marine.value)
  private val player: PlayerId = PlayerId(1)

  private def makeBase(x: Int): EntityBase =
    EntityBase(marineSpec, player, Transform(Vec2.fromInts(x, 0), Fixed.Zero, marineSpec.radius))
  end makeBase

  test("Empty and allOf(IntMap.empty) are empty"):
    assert(EntityShard.Empty.isEmpty)
    assertEquals(EntityShard.Empty.size, 0)
    assert(EntityShard.allOf(IntMap.empty).isEmpty)
    var visited: Int = 0
    EntityShard.Empty.foreach((_, _) => visited += 1)
    assertEquals(visited, 0)

  test("allOf preserves ascending key order and entity references"):
    val entries: Vector[(Int, EntityBase)] = Vector(200 -> makeBase(20), 5 -> makeBase(1), 500 -> makeBase(50))
    val entities: IntMap[EntityBase] = IntMap.from(entries)
    val shard: EntityShard = EntityShard.allOf(entities)

    assertEquals(shard.size, 3)
    val collected = Vector.newBuilder[(Int, EntityBase)]
    shard.foreach((id, base) => collected += (id -> base))
    assertEquals(collected.result(), entries.sortBy(_._1))

  test("shardsOf partitions in ascending order and shares backing arrays across shards"):
    val entities: IntMap[EntityBase] =
      IntMap.from((1 to 10).reverse.map(i => (i * 100) -> makeBase(i)))
    val shards: Vector[EntityShard] = EntityShard.shardsOf(entities, shardSize = 3)

    assertEquals(shards.map(_.size), Vector(3, 3, 3, 1))
    val firstIds: IArray[Int] = shards.head.ids
    val firstBases: IArray[EntityBase] = shards.head.bases
    shards.foreach: shard =>
      assert(shard.ids.asInstanceOf[AnyRef] eq firstIds.asInstanceOf[AnyRef])
      assert(shard.bases.asInstanceOf[AnyRef] eq firstBases.asInstanceOf[AnyRef])

    val collected = Vector.newBuilder[(Int, EntityBase)]
    shards.foreach: shard =>
      shard.foreach((id, base) => collected += (id -> base))
    assertEquals(collected.result(), entities.toVector)

  test("shardsOf handles empty map, shardSize larger than map, and invalid shardSize"):
    assertEquals(EntityShard.shardsOf(IntMap.empty, shardSize = 4), Vector.empty)
    val single: IntMap[EntityBase] = IntMap(42 -> makeBase(1))
    val shards: Vector[EntityShard] = EntityShard.shardsOf(single, shardSize = 64)
    assertEquals(shards.size, 1)
    assertEquals(shards.head.size, 1)
    intercept[IllegalArgumentException](EntityShard.shardsOf(single, shardSize = 0))
end EntityShardSuite
