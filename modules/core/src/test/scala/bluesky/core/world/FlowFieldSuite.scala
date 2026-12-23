package bluesky.core.world

import bluesky.core.math.Vec2
import bluesky.core.model.*
import bluesky.core.scenario.Skirmish80x56
import bluesky.core.sim.*
import munit.FunSuite
import scala.collection.immutable.{ BitSet, IntMap }

final class FlowFieldSuite extends FunSuite:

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
    val openMap: StaticMap = StaticMap.open(GridSize, GridSize)
    val dynamicWall: BitSet = (0 until GridSize).foldLeft(BitSet.empty): (acc, y) =>
      if y != GapRow then acc + openMap.indexOf(WallColumn, y) else acc
    val goal: TileCoord = TileCoord(GoalX, GoalY)

    val fromStatic: FlowField = FlowField.compute(walledMapWithGap, BitSet.empty, goal)
    val fromDynamic: FlowField = FlowField.compute(openMap, dynamicWall, goal)
    assertEquals(fromDynamic, fromStatic)

  test("FlowFieldCache keeps its entries for the same blocked tiles and drops them for any others"):
    val openMap: StaticMap = StaticMap.open(GridSize, GridSize)
    val goal: TileCoord = TileCoord(GoalX, GoalY)
    val goalKey: Int = openMap.indexOf(goal.x, goal.y)
    val field: FlowField = FlowField.compute(openMap, BitSet.empty, goal)

    val populated: FlowFieldCache =
      FlowFieldCache.Empty.forBlocked(BitSet(3)).putAll(0L, Vector(field), Vector(goalKey), openMap)

    assertEquals(populated.get(goalKey), Some(field))
    // Equal as a set, although it is stored in more words.
    assert(populated.forBlocked(BitSet(3, 500) - 500) eq populated)
    Vector(BitSet.empty, BitSet(4), BitSet(3, 4)).foreach: other =>
      assertEquals(populated.forBlocked(other), FlowFieldCache(other, IntMap.empty, IntMap.empty))

    val unchanged: FlowFieldCache =
      populated.putAll(1L, Vector.empty, Vector(goalKey), openMap)
    assert(unchanged eq populated, "Hit-only tick should reuse existing FlowFieldCache instance without allocation")

  test("FlowFieldCache bounds entries to MaxEntries while preserving active goals"):
    val openMap: StaticMap = StaticMap.open(GridSize, GridSize)
    val totalToInsert: Int = FlowFieldCache.MaxEntries + ExtraEntriesBeyondCap
    var cache: FlowFieldCache = FlowFieldCache.Empty
    var lastGoalKey: Int = 0

    for i <- 0 until totalToInsert do
      val goal: TileCoord = TileCoord(i % GridSize, i / GridSize)
      val key: Int = openMap.indexOf(goal.x, goal.y)
      val field: FlowField = FlowField.compute(openMap, BitSet.empty, goal)
      cache = cache.putAll(i.toLong, Vector(field), Vector(key), openMap)
      lastGoalKey = key

    assertEquals(cache.size, FlowFieldCache.MaxEntries)
    assert(cache.get(lastGoalKey).isDefined, "Most recently active goal must not be evicted")
    assert(cache.get(0).isEmpty, "Oldest inactive goal should be evicted first")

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
