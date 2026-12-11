package bluesky.core.world

import bluesky.core.math.Vec2
import bluesky.core.model.TileCoord
import munit.FunSuite
import scala.collection.immutable.BitSet

final class FlowFieldSuite extends FunSuite:

  private inline val GridSize = 12
  private inline val WallColumn = 5
  private inline val GapRow = 9
  private inline val GoalX = 10
  private inline val GoalY = 2
  private inline val StartX = 1
  private inline val StartY = 2
  private inline val MaxSteps = 60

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

end FlowFieldSuite
