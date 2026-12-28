package bluesky.core.sim

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.*
import bluesky.core.world.{ StaticMap, Tile }
import munit.ScalaCheckSuite
import org.scalacheck.{ Gen, Prop, Test }
import scala.collection.immutable.IntMap
import scala.util.Random

/** How units get past others that hold their position, of which their player may know or not. */
final class HoldPositionSuite extends ScalaCheckSuite:
  import PathingWorld.*

  private inline val Runs = 20
  private inline val MaxTurning = 170.0

  override def scalaCheckTestParameters: Test.Parameters =
    super.scalaCheckTestParameters.withMinSuccessfulTests(Runs)
  end scalaCheckTestParameters

  /** A column of `count` units with `num / den` tiles from one to the next. */
  private def column(x: Int, top: Int, count: Int, num: Long, den: Long): Vector[Vec2] =
    Vector.tabulate(count)(i => Vec2(Fixed.fromInt(x), Fixed.fromInt(top) + Fixed.fromRatio(num * i, den)))
  end column

  // Marines that touch each other, right on the way from `West` to `East`
  private val line: Vector[Vec2] = column(26, top = 12, count = 7, num = 3L, den = 4L)

  // Close enough to each other to fill a gap in `wallMap`
  private def gapGuards(top: Int): Vector[Vec2] = column(25, top, count = 4, num = 2L, den = 3L)

  private val bothGaps: Vector[Vec2] = gapGuards(6) ++ gapGuards(24)

  // Like `wallMap`, but without the gap in the south
  private val oneGapMap: StaticMap = StaticMap.fromBuilder(Width, Height): (x, y) =>
    if (x == 24 || x == 25) && y != 6 && y != 7 then Tile.Wall else Tile.Open

  extension (world: World)
    /** Adds marines of `owner`, and returns their ids. */
    private def withMarines(owner: PlayerId, at: Vector[Vec2]): (World, Vector[EntityId]) =
      val ids: Vector[EntityId] = Vector.tabulate(at.size)(i => EntityId(world.state.nextEntityId.value + i))
      (world.spawn(owner, marineKind, at*), ids)
    end withMarines

    /** Adds marines of `owner` that hold their position, and returns their ids. */
    private def withHolders(owner: PlayerId, at: Vector[Vec2]): (World, Vector[EntityId]) =
      val (spawned, ids) = world.withMarines(owner, at)
      (spawned.command(owner, CommandPayload.IssueOrder(ids, UnitOrder.HoldPosition, queued = false)), ids)
    end withHolders
  end extension

  private def assertSolid(history: Vector[World], mover: EntityId, holders: Vector[EntityId]): Unit =
    for
      world <- history
      holder <- holders
    do
      val minGap: Fixed =
        world.state.entities(mover.value).transform.radius + world.state.entities(holder.value).transform.radius
      val gap: Fixed = world.pos(mover).distanceTo(world.pos(holder))
      assert(gap >= minGap - Fixed.fromRatio(1L, 100L), s"$mover overlaps $holder on tick ${world.state.tick.value}")
      assertEquals(world.pos(holder), history.head.pos(holder))
  end assertSolid

  test("units walk around enemies that hold their position"):
    for kind <- Vector(marineKind, tankKind) do
      val (world, holders) = start(openMap).spawn(player1, kind, West).withHolders(player2, line)
      val history: Vector[World] = world.order(moveTo(East), FirstUnit).history(300)
      assertSolid(history, FirstUnit, holders)
      assert(history.last.isAt(FirstUnit, East), s"${nameOf(kind)} only gets to ${history.last.pos(FirstUnit)}")

  test("units stop in front of enemies that hold their position in the only gap"):
    for kind <- Vector(marineKind, tankKind) do
      val (world, holders) = start(oneGapMap).spawn(player1, kind, West).withHolders(player2, gapGuards(6))
      val history: Vector[World] = world.order(moveTo(East), FirstUnit).history(400)
      assertSolid(history, FirstUnit, holders)
      assert(history.last.isIdle(FirstUnit), s"${nameOf(kind)} never gives up")
      val x: Fixed = history.last.pos(FirstUnit).x
      assert(x > Fixed.fromInt(20) && x < Fixed.fromInt(25), s"${nameOf(kind)} stops at $x")

  test("enemies that hold their position out of sight change no step"):
    // Whoever knows of them takes the way through the south from the start.
    val empty: World = start(wallMap).spawn(player1, marineKind, West)
    val (secret, holders) = empty.withHolders(player2, gapGuards(6))
    val order: UnitOrder = moveTo(East)
    val withThem: Vector[World] = secret.order(order, FirstUnit).history(250)
    val without: Vector[World] = empty.step.order(order, FirstUnit).history(250)
    val firstChange: Int = withThem.zip(without).indexWhere((a, b) => a.pos(FirstUnit) != b.pos(FirstUnit))
    assert(firstChange > 0, "The marine does not turn around once it sees them")
    val before: World = withThem(firstChange - 1)
    assert(holders.exists(id => before.sees(before.pos(id))), s"Given away on tick $firstChange")

  test("a patrol turns around in front of units that hold their position"):
    val (world, _) = start(wallMap).spawn(player1, marineKind, West).withHolders(player1, bothGaps)
    val history: Vector[World] = world.order(UnitOrder.Patrol(East), FirstUnit).history(900)
    val targets: Vector[Vec2] = history
      .map(_.state.orders(FirstUnit.value).current)
      .collect { case Some(UnitOrder.Patrol(target, _)) => target }
    assertEquals(targets.size, history.size)
    val turns: Vector[Vec2] = targets.zip(targets.drop(1)).collect { case (from, to) if from != to => to }
    assertEquals(turns.take(2), Vector(West, East))

  test("a unit that gives up goes on with its next order"):
    val (world, _) = start(wallMap).spawn(player1, tankKind, West).withHolders(player1, bothGaps)
    val next: Vec2 = Vec2.fromInts(8, 26)
    val end: World = world.order(moveTo(East), FirstUnit).queue(moveTo(next), FirstUnit).run(600)
    assert(end.isIdle(FirstUnit) && end.isAt(FirstUnit, next), s"The tank ends up at ${end.pos(FirstUnit)}")

  test("units held up by others do not give up because somebody holds their position beside them"):
    // A corridor for one unit at a time, with a niche in its north wall in which somebody holds their position
    val corridorMap: StaticMap = StaticMap.fromBuilder(Width, Height): (x, y) =>
      if x < 18 || x > 30 || y == 14 || (x == 24 && y == 13) then Tile.Open else Tile.Wall
    val niche: Vec2 = Vec2(Fixed.fromRatio(49L, 2L), Fixed.fromRatio(27L, 2L))
    def queue(x: Int, count: Int, step: Fixed): Vector[Vec2] =
      Vector.tabulate(count)(i => Vec2(Fixed.fromInt(x) + step * Fixed.fromInt(i), West.y))
    end queue
    val spacing: Fixed = Fixed.fromRatio(4L, 5L)
    for (ownCount, enemyCount) <- Vector((4, 5), (4, 6), (5, 5), (5, 6), (5, 7)) do
      val (guarded, _) = start(corridorMap).withHolders(player1, Vector(niche))
      val (withOwn, own) = guarded.withMarines(player1, queue(17, ownCount, -spacing))
      val (withBoth, enemies) = withOwn.withMarines(player2, queue(32, enemyCount, spacing))
      val end: World = withBoth
        .command(player2, CommandPayload.IssueOrder(enemies, moveTo(West), queued = false))
        .order(moveTo(East), own*)
        .run(130)
        .destroy(enemies*)
        .run(250)
      own.foreach: id =>
        assert(end.pos(id).x > Fixed.fromInt(36), s"$ownCount against $enemyCount: $id only gets to ${end.pos(id)}")
  test("aircraft fly straight over units that hold their position"):
    def way(isHolding: Boolean): Vector[Vec2] =
      val empty: World = start(openMap).spawn(player1, flyerKind, West)
      val world: World = if isHolding then empty.withHolders(player1, line)._1 else empty.step
      world.order(moveTo(East), FirstUnit).history(130).map(_.pos(FirstUnit))
    end way
    assertEquals(way(isHolding = true), way(isHolding = false))
    assert(way(isHolding = true).last.distanceTo(East) <= Fixed.One)

  /** The sum of all changes of direction on a way, in degrees. */
  private def turning(way: Vector[Vec2]): Double =
    val headings: Vector[Double] = way
      .zip(way.drop(1))
      .map((a, b) => b - a)
      .filterNot(_.isZero)
      .map(step => math.atan2(step.y.toDouble, step.x.toDouble))
    headings.zip(headings.drop(1)).map((a, b) => math.abs(math.IEEEremainder(b - a, 2 * math.Pi)).toDegrees).sum
  end turning

  test("tanks walk around a loose line of units that hold their position without weaving"):
    val loose: Vector[Vec2] = column(26, top = 5, count = 8, num = 3L, den = 1L)
    val turns: Vector[Double] = Vector.tabulate(12): i =>
      val at: Vec2 = Vec2(Fixed.fromInt(10), Fixed.fromInt(7) + Fixed.fromRatio(3L * i, 2L))
      val (world, _) = start(openMap).spawn(player1, tankKind, at).withHolders(player1, loose)
      val history: Vector[World] = world.order(moveTo(East), FirstUnit).history(320)
      assert(history.last.isAt(FirstUnit, East), s"The tank from $at only gets to ${history.last.pos(FirstUnit)}")
      turning(history.takeWhile(!_.isIdle(FirstUnit)).map(_.pos(FirstUnit)))
    val average: Double = turns.sum / turns.size
    assert(average <= MaxTurning, s"The tanks turn by $average degrees on average")

  /** Lets units of both players move and hold their position at random. */
  private def chaos(seed: Long, dropCaches: Boolean): World =
    val random: Random = Random(seed)
    def spot(): Vec2 = Vec2.fromInts(5 + random.nextInt(18) + 20 * random.nextInt(2), 3 + random.nextInt(Height - 6))
    val kinds: Vector[UnitKindId] = Vector(marineKind, tankKind, scoutKind)
    val battle: World = (0 until 16).foldLeft(start(wallMap)): (world, i) =>
      world.spawn(if i % 2 == 0 then player1 else player2, kinds(random.nextInt(kinds.size)), spot())
    (0 until 150).foldLeft(battle): (world, tick) =>
      val owner: PlayerId = if random.nextBoolean() then player1 else player2
      val units: Vector[EntityId] = world.state.entities.iterator
        .collect { case (id, base) if base.owner == owner && !base.spec.isBuilding => EntityId(id) }
        .filter(_ => random.nextInt(3) == 0)
        .toVector
      val order: UnitOrder = if random.nextInt(3) == 0 then UnitOrder.HoldPosition else moveTo(spot())
      val ready: World =
        if dropCaches then world.copy(state = world.state.copy(flowFieldCaches = IntMap.empty)) else world
      if tick % 5 == 0 then ready.command(owner, CommandPayload.IssueOrder(units, order, queued = false))
      else ready.step
  end chaos

  property("battles with units that hold their position replay bit-identically, with and without cached flow fields"):
    Prop.forAll(Gen.long): seed =>
      val first: World = chaos(seed, dropCaches = false)
      val again: World = chaos(seed, dropCaches = false)
      assertEquals(again.state, first.state)
      assertEquals(again.events, first.events)
      assertEquals(StateHash.compute(chaos(seed, dropCaches = true).state), StateHash.compute(first.state))
      Prop.passed

end HoldPositionSuite
