package bluesky.core.sim

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.*
import bluesky.core.scenario.StandardUnits
import bluesky.core.util.IntPairs
import munit.ScalaCheckSuite
import org.scalacheck.Gen
import org.scalacheck.Prop.*
import scala.collection.immutable.IntMap

/** Large `BatchUpdateMovement` deltas rebuild whole tables in one pass. The result must be the same as with one delta
  * for each update, which are too small for that.
  */
final class ReducerBatchSuite extends ScalaCheckSuite:
  private inline val DefaultSeed = 7L
  private inline val MaxId = 90
  private inline val MaxUpdates = 120

  private val spec: UnitSpec = StandardUnits.Specs(UnitKinds.Marine.value)
  private val player: PlayerId = PlayerId(1)
  private val rules: GameRules = GameRules.fromSpecs(Seq(spec))
  private val emptyState: GameState = GameState.initial(DefaultSeed, Vector(PlayerState(player, 0, 0, 0, 0, 0)))

  private def transformAt(x: Int, y: Int): Transform =
    Transform(Vec2.fromInts(x, y), Fixed.Zero, spec.radius)
  end transformAt

  private def orderTo(x: Int, y: Int): OrderQueue = OrderQueue(Vector(UnitOrder.MoveTo(Vec2.fromInts(x, y))))

  private val genIds: Gen[Vector[Int]] =
    for
      count <- Gen.choose(0, MaxId)
      ids <- Gen.pick(count, 1 to MaxId)
    yield ids.toVector

  /** Not every entity has a velocity and orders, and some entries are left without an entity. */
  private val genState: Gen[GameState] =
    for
      entityIds <- genIds
      velocityIds <- genIds
      orderIds <- genIds
    yield emptyState.copy(
      entities = IntMap.from(entityIds.map(id => id -> EntityBase(spec, player, transformAt(id, 0)))),
      velocities = IntMap.from(velocityIds.map(id => id -> Vec2.fromInts(id, 0))),
      orders = IntMap.from(orderIds.map(id => id -> orderTo(id, 0))),
    )

  /** Ids to update, some of them without an entity and some more than once. Movement always sends them in order. */
  private val genUpdateIds: Gen[Vector[Int]] =
    for
      count <- Gen.choose(0, MaxUpdates)
      ids <- Gen.listOfN(count, Gen.choose(1, MaxId))
      isSorted <- Gen.frequency(3 -> true, 1 -> false)
    yield if isSorted then ids.toVector.sorted else ids.toVector

  /** Gives each update a value of its own, so that it matters which one comes last. */
  private def updatesOf[A <: AnyRef](ids: Vector[Int])(valueOf: (Int, Int) => A): IntPairs[A] =
    IntPairs.from(ids.zipWithIndex.map((id, index) => id -> valueOf(id, index + 1)))
  end updatesOf

  private def singlesOf[A <: AnyRef](updates: IntPairs[A]): Vector[IntPairs[A]] =
    Vector.tabulate(updates.size)(index => IntPairs.single(updates.keys(index), updates.valueAt(index)))
  end singlesOf

  private def movement(
    transforms: IntPairs[Transform],
    velocities: IntPairs[Vec2],
    orders: IntPairs[OrderQueue],
  ): WorldDelta =
    WorldDelta.BatchUpdateMovement(transforms, velocities, orders)
  end movement

  private def assertSameAsSingles(
    state: GameState,
    transforms: IntPairs[Transform],
    velocities: IntPairs[Vec2],
    orders: IntPairs[OrderQueue],
  ): Unit =
    val batch: WorldDelta = movement(transforms, velocities, orders)
    val singles: Vector[WorldDelta] =
      singlesOf(transforms).map(movement(_, IntPairs.empty, IntPairs.empty)) ++
        singlesOf(velocities).map(movement(IntPairs.empty, _, IntPairs.empty)) ++
        singlesOf(orders).map(movement(IntPairs.empty, IntPairs.empty, _))
    val expected: GameState =
      singles.foldLeft(state)((acc, single) => Reducer.applyDeltas(acc, Vector(single), rules)._1)

    val (alone, _) = Reducer.applyDeltas(state, Vector(batch), rules)
    assertEquals(alone, expected)
    val (amongOthers, _) = Reducer.applyDeltas(state, Vector(batch, WorldDelta.AdvanceTick), rules)
    assertEquals(amongOthers, expected.copy(tick = expected.tick.next))
  end assertSameAsSingles

  property("a batch of movement updates gives the same state as its updates one by one"):
    forAll(genState, genUpdateIds, genUpdateIds, genUpdateIds): (state, transformIds, velocityIds, orderIds) =>
      assertSameAsSingles(
        state,
        updatesOf(transformIds)(transformAt),
        updatesOf(velocityIds)(Vec2.fromInts),
        updatesOf(orderIds)(orderTo),
      )

  test("a large batch adds missing entries, takes the last of repeated updates, and skips dead entities"):
    val ids: Vector[Int] = (1 to MaxId).toVector
    val (deadId, repeatedId, lastValue) = (10, 20, 7)
    val state: GameState = emptyState.copy(
      entities = IntMap.from(ids.filter(_ != deadId).map(id => id -> EntityBase(spec, player, transformAt(id, 0)))),
      // Half of the entries are missing, and there are still enough for a rebuild.
      velocities = IntMap.from(ids.filter(_ % 2 == 0).map(_ -> Vec2.UnitX)),
    )
    val updated: Vector[(Int, Vec2)] =
      ids.flatMap: id =>
        val first: (Int, Vec2) = id -> Vec2.fromInts(id, 1)
        if id == repeatedId then Vector(first, id -> Vec2.fromInts(id, lastValue)) else Vector(first)
    val (after, _) =
      Reducer.applyDeltas(state, Vector(movement(IntPairs.empty, IntPairs.from(updated), IntPairs.empty)), rules)

    val expected: IntMap[Vec2] =
      IntMap.from(ids.map(id => id -> Vec2.fromInts(id, 1))) ++
        Vector(deadId -> Vec2.UnitX, repeatedId -> Vec2.fromInts(repeatedId, lastValue))
    assertEquals(after.velocities, expected)
end ReducerBatchSuite
