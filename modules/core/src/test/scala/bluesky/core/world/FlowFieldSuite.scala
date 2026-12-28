package bluesky.core.world

import bluesky.core.math.Vec2
import bluesky.core.model.*
import bluesky.core.scenario.Skirmish80x56
import bluesky.core.sim.*
import bluesky.core.util.SortedVector
import munit.ScalaCheckSuite
import org.scalacheck.{ Gen, Prop }
import scala.collection.immutable.{ BitSet, IntMap }

final class FlowFieldSuite extends ScalaCheckSuite:

  private inline val GridSize = 12
  private inline val WallColumn = 5
  private inline val GapRow = 9
  private inline val GoalX = 10
  private inline val GoalY = 2
  private inline val StartX = 1
  private inline val StartY = 2
  private inline val MaxSteps = 60
  private inline val ExtraEntriesBeyondCap = 10
  private inline val DeterminismTicks = 25
  private inline val HeldCost = 100000

  private val openMap: StaticMap = StaticMap.open(GridSize, GridSize)

  private val walledMapWithGap: StaticMap =
    StaticMap.fromBuilder(GridSize, GridSize): (x, y) =>
      if x == WallColumn && y != GapRow then Tile.Wall else Tile.Open

  private val sealedWallMap: StaticMap =
    StaticMap.fromBuilder(GridSize, GridSize): (x, _) =>
      if x == WallColumn then Tile.Wall else Tile.Open

  test("flow field routes cleanly around a vertical wall through a gap"):
    val goal: TileCoord = TileCoord(GoalX, GoalY)
    val start: TileCoord = TileCoord(StartX, StartY)
    val field: FlowField = FlowField.compute(walledMapWithGap, BitSet.empty, goal)

    assert(field.isReachable(start))
    assert(!field.isReachable(TileCoord(WallColumn, StartY)))
    assertEquals(field.directionAt(goal), Vec2.Zero)

    // Follow flow-field arrows from start to goal
    var current: TileCoord = start
    var steps: Int = 0
    while current != goal && steps < MaxSteps do
      val dir: Vec2 = field.directionAt(current)
      assert(!dir.isZero, s"Stuck at $current with zero flow direction")
      val stepX: Int = if dir.x.isPositive then 1 else if dir.x.isNegative then -1 else 0
      val stepY: Int = if dir.y.isPositive then 1 else if dir.y.isNegative then -1 else 0
      current = TileCoord(current.x + stepX, current.y + stepY)
      assert(walledMapWithGap.isWalkable(current), s"Flow field stepped into wall at $current")
      steps += 1

    assertEquals(current, goal)

  test("unreachable region behind a sealed wall has zero direction and isReachable == false"):
    val goal: TileCoord = TileCoord(GoalX, GoalY)
    val isolated: TileCoord = TileCoord(StartX, StartY)
    val field: FlowField = FlowField.compute(sealedWallMap, BitSet.empty, goal)

    assert(field.isReachable(goal))
    assert(!field.isReachable(isolated))
    assertEquals(field.directionAt(isolated), Vec2.Zero)

  test("dynamicBlocked tiles are avoided identically to static walls"):
    val dynamicWall: BitSet = (0 until GridSize).foldLeft(BitSet.empty): (acc, y) =>
      if y != GapRow then acc + openMap.indexOf(WallColumn, y) else acc
    val goal: TileCoord = TileCoord(GoalX, GoalY)

    val fromStatic: FlowField = FlowField.compute(walledMapWithGap, BitSet.empty, goal)
    val fromDynamic: FlowField = FlowField.compute(openMap, dynamicWall, goal)
    assertEquals(fromDynamic, fromStatic)
    assertEquals(fromDynamic.hashCode(), fromStatic.hashCode())

  test("equals and hashCode account for building even when distances and directions match"):
    val goal: TileCoord = TileCoord(5, 5)
    val blocked: BitSet = BitSet.fromSpecific(
      Vector(goal, TileCoord(4, 4), TileCoord(6, 4), TileCoord(4, 6), TileCoord(6, 6))
        .map(tile => openMap.indexOf(tile.x, tile.y)),
    )
    val mask: IArray[Boolean] = FlowField.buildPassabilityMask(openMap, blocked)
    val withoutBuilding: FlowField = FlowField.computeWithMask(openMap, mask, BitSet.empty, goal, None)
    val withBuilding: FlowField =
      FlowField.computeWithMask(openMap, mask, BitSet.empty, goal, Some(Footprint(goal, 1)))
    val withSameBuilding: FlowField =
      FlowField.computeWithMask(openMap, mask, BitSet.empty, goal, Some(Footprint(goal, 1)))

    assertNotEquals(withBuilding, withoutBuilding)
    assertNotEquals(withBuilding.hashCode(), withoutBuilding.hashCode())
    assertEquals(withBuilding, withSameBuilding)
    assertEquals(withBuilding.hashCode(), withSameBuilding.hashCode())

  test("held tiles are avoided while there is a way around them, and crossed when there is none"):
    val goal: TileCoord = TileCoord(GoalX, GoalY)
    val start: TileCoord = TileCoord(WallColumn - 2, GapRow)
    val gap: Int = openMap.indexOf(WallColumn, GapRow)
    val column: BitSet = BitSet.fromSpecific((0 until GridSize).map(openMap.indexOf(WallColumn, _)))
    val open: IArray[Boolean] = FlowField.buildPassabilityMask(openMap, BitSet.empty)
    val walled: IArray[Boolean] = FlowField.buildPassabilityMask(openMap, column - gap)

    // All but one tile of a column are held: the way leads through that one, as if the others were walls.
    val around: FlowField = FlowField.computeWithMask(openMap, open, column - gap, goal, None)
    val aroundWalls: FlowField = FlowField.computeWithMask(openMap, walled, BitSet.empty, goal, None)
    assert(!around.isCutOff(start))
    assertEquals(around.distanceAt(start), aroundWalls.distanceAt(start))

    // The only gap in a wall is held.
    val through: FlowField = FlowField.computeWithMask(openMap, walled, BitSet(gap), goal, None)
    assert(through.isCutOff(start) && through.isReachable(start))
    assert(!through.isCutOff(TileCoord(WallColumn + 1, GapRow)))

    // A goal on a held tile is not cut off.
    val onHeld: FlowField = FlowField.computeWithMask(openMap, open, BitSet(openMap.indexOf(GoalX, GoalY)), goal, None)
    assert(!onHeld.isCutOff(start))

  test("a goal in the middle of several held tiles only cuts off those behind other held tiles"):
    val goal: TileCoord = TileCoord(GoalX, GoalY)
    val start: TileCoord = TileCoord(WallColumn - 2, GapRow)
    val open: IArray[Boolean] = FlowField.buildPassabilityMask(openMap, BitSet.empty)
    val aroundGoal: BitSet = BitSet.fromSpecific:
      for
        y <- GoalY - 1 to GoalY + 1
        x <- GoalX - 1 to GoalX + 1
      yield openMap.indexOf(x, y)
    val field: FlowField = FlowField.computeWithMask(openMap, open, aroundGoal, goal, None)
    assert(field.isGoalHeld)
    assert(field.isAtHeldTile(goal))
    assert(!field.isCutOff(start) && !field.isAtHeldTile(start))
    val lastFree: TileCoord =
      Iterator.iterate(start)(field.nextTileFrom(_).get).find(field.isAtHeldTile).get
    assertEquals(math.max(math.abs(lastFree.x - GoalX), math.abs(lastFree.y - GoalY)), 2)

    val column: BitSet = BitSet.fromSpecific((0 until GridSize).map(openMap.indexOf(WallColumn, _)))
    val behindColumn: FlowField = FlowField.computeWithMask(openMap, open, aroundGoal | column, goal, None)
    assert(behindColumn.isCutOff(start))

  private def tilesOf(building: Footprint): Vector[TileCoord] =
    for
      y <- Vector.range(building.anchor.y, building.anchor.y + building.size)
      x <- Vector.range(building.anchor.x, building.anchor.x + building.size)
    yield TileCoord(x, y)
  end tilesOf

  /** The flow field toward `goal` inside `building`, on open ground with some more blocked tiles. */
  private def fieldInto(building: Footprint, goal: TileCoord, alsoBlocked: Vector[TileCoord]): FlowField =
    val blocked: BitSet =
      BitSet.fromSpecific((tilesOf(building) ++ alsoBlocked).map(tile => openMap.indexOf(tile.x, tile.y)))
    val mask: IArray[Boolean] = FlowField.buildPassabilityMask(openMap, blocked)
    FlowField.computeWithMask(openMap, mask, BitSet.empty, goal, Some(building))
  end fieldInto

  private def endOfWay(field: FlowField, start: TileCoord): TileCoord =
    Iterator.iterate(Option(start))(_.flatMap(field.nextTileFrom)).takeWhile(_.isDefined).flatten.toVector.last
  end endOfWay

  test("a flow field into a building leads straight to the side it is approached from, for even and odd sizes"):
    Vector(2, 3, 4).foreach: size =>
      val building: Footprint = Footprint(TileCoord(4, 4), size)
      val far: Int = 4 + size
      tilesOf(building).foreach: goal =>
        val field: FlowField = fieldInto(building, goal, Vector.empty)
        (4 until far).foreach: i =>
          val ways: Vector[(TileCoord, TileCoord)] = Vector(
            TileCoord(1, i) -> TileCoord(3, i),
            TileCoord(far + 2, i) -> TileCoord(far, i),
            TileCoord(i, 1) -> TileCoord(i, 3),
            TileCoord(i, far + 2) -> TileCoord(i, far),
          )
          ways.foreach: (start, end) =>
            assertEquals(endOfWay(field, start), end, s"size $size, goal $goal, from $start")
        Vector(TileCoord(3, 3), TileCoord(far, 3), TileCoord(3, far), TileCoord(far, far)).foreach: corner =>
          assertEquals(field.distanceAt(corner), 10, s"size $size, goal $goal: should not end at $corner")

  test("a flow field into a building leads to the nearest free tile beside it when a side is blocked"):
    val building: Footprint = Footprint(TileCoord(4, 4), 4)
    val westSide: Vector[TileCoord] = Vector.tabulate(4)(i => TileCoord(3, 4 + i))
    val field: FlowField = fieldInto(building, TileCoord(6, 6), westSide)
    assertEquals(endOfWay(field, TileCoord(1, 4)), TileCoord(4, 3))
    assertEquals(endOfWay(field, TileCoord(1, 7)), TileCoord(4, 8))

  test("a flow field into a building without a free side still leads to the ground around it"):
    val building: Footprint = Footprint(TileCoord(4, 4), 2)
    val sides: Vector[TileCoord] =
      Vector(4, 5).flatMap(i => Vector(TileCoord(3, i), TileCoord(6, i), TileCoord(i, 3), TileCoord(i, 6)))
    assert(fieldInto(building, TileCoord(5, 5), sides).isReachable(TileCoord(StartX, StartY)))

  test("a goal deep inside wide water (> 3 tiles from shore) still routes ground units to the nearest shore"):
    val bayMap: StaticMap = StaticMap.fromBuilder(20, 20): (x, y) =>
      if x >= 10 && y <= 9 then Tile.Water
      else if x == 8 && y <= 14 then Tile.Wall
      else Tile.Open
    val deepWaterGoal: TileCoord = TileCoord(18, 1) // 9 tiles offshore from nearest land
    val start: TileCoord = TileCoord(2, 2)
    val field: FlowField = FlowField.compute(bayMap, BitSet.empty, deepWaterGoal)

    assert(field.isReachable(start), "Ground unit must find a route to the shore for a deep-water goal")
    val shoreEnd: TileCoord = endOfWay(field, start)
    assert(bayMap.isWalkable(shoreEnd), s"Route ended on non-walkable tile $shoreEnd")
    assertEquals(field.distanceAt(shoreEnd), 0)

  private val tiles: Gen[TileCoord] =
    Gen.zip(Gen.choose(0, GridSize - 1), Gen.choose(0, GridSize - 1)).map((x, y) => TileCoord(x, y))

  /** The tiles one step from `from` with the cost of the step. A diagonal one needs both tiles beside it to be free. */
  private def stepsFrom(from: TileCoord, isFree: TileCoord => Boolean): Vector[(TileCoord, Int)] =
    for
      dy <- Vector(-1, 0, 1)
      dx <- Vector(-1, 0, 1)
      if dx != 0 || dy != 0
      to = TileCoord(from.x + dx, from.y + dy)
      if isFree(to) && isFree(TileCoord(to.x, from.y)) && isFree(TileCoord(from.x, to.y))
    yield (to, if dx != 0 && dy != 0 then 14 else 10)
  end stepsFrom

  property("every direction is the first step of a shortest way, however many obstacles there are"):
    Prop.forAll(tiles, Gen.choose(0, 60).flatMap(Gen.listOfN(_, tiles))): (goal, obstacles) =>
      val blocked: Set[TileCoord] = obstacles.toSet - goal
      val field: FlowField =
        FlowField.compute(openMap, BitSet.fromSpecific(blocked.map(tile => openMap.indexOf(tile.x, tile.y))), goal)
      def isFree(tile: TileCoord): Boolean = openMap.inBounds(tile) && !blocked.contains(tile)

      assertEquals(field.distanceAt(goal), 0)
      assertEquals(field.nextTileFrom(goal), None)
      for
        y <- 0 until GridSize
        x <- 0 until GridSize
        tile = TileCoord(x, y)
        if tile != goal
      do
        val ways: Vector[(TileCoord, Int)] =
          if isFree(tile) then
            stepsFrom(tile, isFree).collect:
              case (next, cost) if field.isReachable(next) => (next, field.distanceAt(next) + cost)
          else Vector.empty
        assertEquals(field.isReachable(tile), ways.nonEmpty, s"$tile")
        field.nextTileFrom(tile) match
          case Some(next) =>
            assertEquals(field.distanceAt(tile), ways.map(_._2).min, s"$tile")
            assert(ways.contains((next, field.distanceAt(tile))), s"$tile leads to $next, which is a detour")
          case None =>
            assert(ways.isEmpty, s"$tile has a way to the goal, but no direction")
      Prop.passed

  property("every direction is the first step of a way that crosses as few held tiles as possible"):
    val someTiles: Gen[List[TileCoord]] = Gen.choose(0, 40).flatMap(Gen.listOfN(_, tiles))
    Prop.forAll(tiles, someTiles, someTiles): (goal, obstacles, holders) =>
      val blocked: Set[TileCoord] = obstacles.toSet - goal
      val held: Set[TileCoord] = holders.toSet
      def indicesOf(coords: Set[TileCoord]): BitSet =
        BitSet.fromSpecific(coords.map(tile => openMap.indexOf(tile.x, tile.y)))
      def isFree(tile: TileCoord): Boolean = openMap.inBounds(tile) && !blocked.contains(tile)
      def crossingCost(from: TileCoord, to: TileCoord): Int =
        val isBetweenHeld: Boolean =
          from.x != to.x && from.y != to.y &&
            (held.contains(TileCoord(from.x, to.y)) || held.contains(TileCoord(to.x, from.y)))
        (if held.contains(to) then HeldCost else 0) + (if isBetweenHeld then HeldCost else 0)
      end crossingCost

      val mask: IArray[Boolean] = FlowField.buildPassabilityMask(openMap, indicesOf(blocked))
      val field: FlowField = FlowField.computeWithMask(openMap, mask, indicesOf(held), goal, None)
      assertEquals(field.distanceAt(goal), 0)
      assertEquals(field.isGoalHeld, held.contains(goal))
      for
        y <- 0 until GridSize
        x <- 0 until GridSize
        tile = TileCoord(x, y)
        if tile != goal && isFree(tile)
      do
        val ways: Vector[(TileCoord, Int)] =
          stepsFrom(tile, isFree).collect:
            case (next, cost) if field.isReachable(next) =>
              (next, field.distanceAt(next) + cost + crossingCost(tile, next))
        assertEquals(field.isReachable(tile), ways.nonEmpty, s"$tile")
        field.nextTileFrom(tile) match
          case Some(next) =>
            assertEquals(field.distanceAt(tile), ways.map(_._2).min, s"$tile")
            assert(ways.contains((next, field.distanceAt(tile))), s"$tile leads to $next, which is a detour")
          case None =>
            assert(ways.isEmpty, s"$tile has a way to the goal, but no direction")
      Prop.passed

  test("a passability mask of another size than the map is refused"):
    val mask: IArray[Boolean] = FlowField.buildPassabilityMask(StaticMap.open(GridSize, GridSize + 1), BitSet.empty)
    intercept[IllegalArgumentException]:
      FlowField.computeWithMask(openMap, mask, BitSet.empty, TileCoord(GoalX, GoalY), None)

  test("FlowFieldCache keeps its entries for the same blocked tiles and drops them for any others"):
    val goal: TileCoord = TileCoord(GoalX, GoalY)
    val goalKey: Int = openMap.indexOf(goal.x, goal.y)
    val field: FlowField = FlowField.compute(openMap, BitSet.empty, goal)

    val activeGoals: SortedVector[Int] = SortedVector.fromSorted(Vector(goalKey))
    val populated: FlowFieldCache =
      FlowFieldCache.Empty.forTiles(BitSet(3), BitSet.empty).putAll(0L, Vector(field), activeGoals, openMap)

    assertEquals(populated.get(goalKey), Some(field))
    // Equal as a set, although it is stored in more words.
    assert(populated.forTiles(BitSet(3, 500) - 500, BitSet.empty) eq populated)
    Vector(BitSet.empty, BitSet(4), BitSet(3, 4)).foreach: other =>
      assertEquals(
        populated.forTiles(other, BitSet.empty),
        FlowFieldCache(other, BitSet.empty, IntMap.empty, IntMap.empty),
      )
    assertEquals(
      populated.forTiles(BitSet(3), BitSet(4)),
      FlowFieldCache(BitSet(3), BitSet(4), IntMap.empty, IntMap.empty),
    )

    val unchanged: FlowFieldCache =
      populated.putAll(1L, Vector.empty, SortedVector.fromSorted(Vector(goalKey)), openMap)
    assert(unchanged eq populated, "Hit-only tick should reuse existing FlowFieldCache instance without allocation")

  test("FlowFieldCache bounds entries to MaxEntries while preserving active goals"):
    val totalToInsert: Int = FlowFieldCache.MaxEntries + ExtraEntriesBeyondCap
    var cache: FlowFieldCache = FlowFieldCache.Empty
    var lastGoalKey: Int = 0

    for i <- 0 until totalToInsert do
      val goal: TileCoord = TileCoord(i % GridSize, i / GridSize)
      val key: Int = openMap.indexOf(goal.x, goal.y)
      val field: FlowField = FlowField.compute(openMap, BitSet.empty, goal)
      cache = cache.putAll(i.toLong, Vector(field), SortedVector.fromSorted(Vector(key)), openMap)
      lastGoalKey = key

    assertEquals(cache.size, FlowFieldCache.MaxEntries)
    assert(cache.get(lastGoalKey).isDefined, "Most recently active goal must not be evicted")
    assert(cache.get(0).isEmpty, "Oldest inactive goal should be evicted first")

  test("FlowFieldCache protects older active goals and evicts the oldest inactive goal"):
    var cache: FlowFieldCache = FlowFieldCache.Empty
    for i <- 0 until FlowFieldCache.MaxEntries do
      val goal: TileCoord = TileCoord(i % GridSize, i / GridSize)
      val field: FlowField = FlowField.compute(openMap, BitSet.empty, goal)
      cache = cache.putAll(i.toLong, Vector(field), SortedVector.empty, openMap)

    val overflowIdx: Int = FlowFieldCache.MaxEntries
    val overflowGoal: TileCoord = TileCoord(overflowIdx % GridSize, overflowIdx / GridSize)
    val overflowKey: Int = openMap.indexOf(overflowGoal.x, overflowGoal.y)
    val overflowField: FlowField = FlowField.compute(openMap, BitSet.empty, overflowGoal)

    // Keep key 0 (tick 0) active alongside the new key so key 1 (tick 1) is evicted instead.
    val activeGoals: SortedVector[Int] = SortedVector.fromSorted(Vector(0, overflowKey))
    val updated: FlowFieldCache =
      cache.putAll(overflowIdx.toLong, Vector(overflowField), activeGoals, openMap)

    assertEquals(updated.size, FlowFieldCache.MaxEntries)
    assert(updated.get(0).isDefined, "Older active goal must be protected from eviction")
    assert(updated.get(overflowKey).isDefined, "Newly inserted active goal must be retained")
    assert(updated.get(1).isEmpty, "Oldest inactive goal should be evicted first")
    assert(updated.get(2).isDefined, "Newer inactive goal should remain cached")

  test("FlowFieldCache is excluded from StateHash and cached vs uncached ticks stay bit-identical"):
    val rules: GameRules = Skirmish80x56.rules
    val initial: GameState = Skirmish80x56.buildInitialState(Skirmish80x56.DefaultSeed)
    val p1Units: Vector[EntityId] = initial.entities.iterator
      .collect:
        case (rawId, base) if base.owner == Skirmish80x56.Player1 && base.spec.moveSpeed.isPositive =>
          EntityId(rawId)
      .toVector
    val tick0Cmds: Vector[PlayerCommand] = Vector(
      PlayerCommand(
        Tick.Zero,
        Skirmish80x56.Player1,
        CommandPayload.IssueOrder(p1Units, UnitOrder.AttackMove(Vec2.fromInts(70, 28)), queued = false),
      ),
    )

    var cachedState: GameState = initial
    var uncachedState: GameState = initial
    for t <- 0 until DeterminismTicks do
      val cmds: Vector[PlayerCommand] = if t == 0 then tick0Cmds else Vector.empty
      cachedState = Simulation.step(cachedState, cmds, rules)._1
      uncachedState = Simulation.step(uncachedState.copy(flowFieldCaches = IntMap.empty), cmds, rules)._1

    assert(
      cachedState.flowFieldCaches.valuesIterator.exists(!_.isEmpty),
      "Expected FlowFieldCache to be populated after movement ticks",
    )
    assertEquals(StateHash.compute(cachedState), StateHash.compute(uncachedState))
    assertEquals(
      StateHash.compute(cachedState),
      StateHash.compute(cachedState.copy(flowFieldCaches = IntMap.empty)),
    )

end FlowFieldSuite
