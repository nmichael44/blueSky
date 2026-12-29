package bluesky.core.sim

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.*
import bluesky.core.scenario.StandardUnits
import bluesky.core.world.{ Footprint, StaticMap, Tile }
import munit.FunSuite
import scala.collection.immutable.IntMap

final class MovementSuite extends FunSuite:

  private inline val Seed = 7L
  private inline val MapSize = 20
  private inline val WallX = 8
  private inline val GapY = 14
  private inline val UnitSpeed = 4
  private inline val FastUnitSpeed = 10
  private inline val GroundHp = 50
  private inline val AirHp = 80
  private inline val WaypointTicks = 120L
  private inline val WallNavTicks = 220L
  private inline val ClumpCount = 30
  private inline val ClumpSpreadTicks = 40L
  private inline val PileSettleTicks = 200L
  private inline val ArrivalTolerance = 1
  private inline val FastStepOffsetNum = 3L
  private inline val FastStepOffsetDen = 8L
  private inline val FastStepTicks = 2L
  private inline val FastSettleTicks = 3L

  private val player1: PlayerId = PlayerId(1)
  private val groundKind: UnitKindId = UnitKindId(1)
  private val airKind: UnitKindId = UnitKindId(2)
  private val fastKind: UnitKindId = UnitKindId(3)
  // Twice the radius of the units, less a little, because the push fades out as they get there.
  private val SettledDistance: Fixed = Fixed.fromRatio(74L, 100L)

  private val walledMap: StaticMap =
    StaticMap.fromBuilder(MapSize, MapSize): (x, y) =>
      if x == WallX && y != GapY then Tile.Wall else Tile.Open

  private val rules: GameRules = GameRules.fromSpecs(
    specs = Seq(
      UnitSpec(
        kind = groundKind,
        name = "Marine",
        maxHp = Fixed.fromInt(GroundHp),
        moveSpeed = Fixed.fromInt(UnitSpeed),
        radius = Fixed.fromRatio(3L, 8L),
        supplyCost = 1,
        layer = MovementLayer.Ground,
      ),
      UnitSpec(
        kind = airKind,
        name = "Scout",
        maxHp = Fixed.fromInt(AirHp),
        moveSpeed = Fixed.fromInt(UnitSpeed),
        radius = Fixed.fromRatio(3L, 8L),
        supplyCost = 1,
        layer = MovementLayer.Air,
      ),
      UnitSpec(
        kind = fastKind,
        name = "Interceptor",
        maxHp = Fixed.fromInt(AirHp),
        moveSpeed = Fixed.fromInt(FastUnitSpeed),
        radius = Fixed.fromRatio(3L, 8L),
        supplyCost = 1,
        layer = MovementLayer.Air,
      ),
    ),
    map = walledMap,
  )

  private def freshState: GameState =
    GameState.initial(Seed, Vector(PlayerState(player1, 50, 0, 0, 100, 0)))
  end freshState

  /** Runs `script` from `start` for `ticks`, asserting every tick that each unit in `headings` stays clear of blocked
    * tiles and never moves against its heading.
    */
  private def runWallChecked(
    start: GameState,
    rules: GameRules,
    script: Map[Tick, Vector[PlayerCommand]],
    ticks: Long,
    headings: Vector[(EntityId, Vec2)],
  ): GameState =
    var current: GameState = start
    var t: Long = 0L
    while t < ticks do
      val (next, _) = Simulation.step(current, script.getOrElse(current.tick, Vector.empty), rules)
      headings.foreach: (id, heading) =>
        val transform: Transform = next.entityOf(id).get.transform
        val pos: Vec2 = transform.position
        assert(
          MovementPhase.canOccupy(pos, transform.radius, rules.map, next.dynamicBlocked),
          s"$id overlaps a blocked tile on tick ${next.tick.value}: $pos",
        )
        current.entityOf(id).foreach: prev =>
          val progress: Fixed = (pos - prev.transform.position).dot(heading)
          assert(!progress.isNegative, s"$id moved backward on tick ${next.tick.value}: $pos")
      current = next
      t += 1L
    current
  end runWallChecked

  test("unit follows shift-queued MoveTo waypoints and pops completed orders"):
    val start: Vec2 = Vec2.fromInts(2, 2)
    val wp1: Vec2 = Vec2.fromInts(5, 2)
    val wp2: Vec2 = Vec2.fromInts(5, 6)

    val script: Map[Tick, Vector[PlayerCommand]] = Map(
      Tick(0L) -> Vector(PlayerCommand(Tick(0L), player1, CommandPayload.SpawnUnit(groundKind, start))),
      Tick(1L) -> Vector(
        PlayerCommand(
          Tick(1L),
          player1,
          CommandPayload.IssueOrder(Vector(EntityId.First), UnitOrder.MoveTo(wp1), queued = false),
        ),
        PlayerCommand(
          Tick(1L),
          player1,
          CommandPayload.IssueOrder(Vector(EntityId.First), UnitOrder.MoveTo(wp2), queued = true),
        ),
      ),
    )

    val (finalState, _) = Simulation.runScript(freshState, rules, script, WaypointTicks)
    val finalPos: Vec2 = finalState.entityOf(EntityId.First).get.transform.position
    assert(finalPos.distanceTo(wp2) <= Fixed.fromInt(ArrivalTolerance), s"Expected near $wp2, got $finalPos")
    assertEquals(finalState.orders.get(EntityId.First.value), Some(OrderQueue.Empty))

  test("ground unit navigates around wall via FlowField while air unit flies straight over"):
    val groundStart: Vec2 = Vec2.fromInts(3, 3)
    val airStart: Vec2 = Vec2.fromInts(3, 4)
    val goal: Vec2 = Vec2.fromInts(14, 3)

    val groundId: EntityId = EntityId.First
    val airId: EntityId = groundId.next

    val script: Map[Tick, Vector[PlayerCommand]] = Map(
      Tick(0L) -> Vector(
        PlayerCommand(Tick(0L), player1, CommandPayload.SpawnUnit(groundKind, groundStart)),
        PlayerCommand(Tick(0L), player1, CommandPayload.SpawnUnit(airKind, airStart)),
      ),
      Tick(1L) -> Vector(
        PlayerCommand(
          Tick(1L),
          player1,
          CommandPayload.IssueOrder(Vector(groundId, airId), UnitOrder.MoveTo(goal), queued = false),
        ),
      ),
    )

    // Step tick-by-tick to assert the ground unit NEVER enters a blocked wall tile
    var current: GameState = freshState
    var t: Long = 0L
    while t < WallNavTicks do
      val cmds: Vector[PlayerCommand] = script.getOrElse(current.tick, Vector.empty)
      val (next, _) = Simulation.step(current, cmds, rules)
      next.entityOf(groundId).foreach: base =>
        val tile: TileCoord = walledMap.worldToTile(base.transform.position)
        assert(walledMap.isWalkable(tile), s"Ground unit clipped into wall at $tile on tick ${next.tick.value}")
      current = next
      t += 1L

    val groundPos: Vec2 = current.entityOf(groundId).get.transform.position
    val airPos: Vec2 = current.entityOf(airId).get.transform.position
    assert(
      groundPos.distanceTo(goal) <= Fixed.fromInt(ArrivalTolerance),
      s"Ground unit did not reach $goal: $groundPos",
    )
    assert(airPos.distanceTo(goal) <= Fixed.fromInt(ArrivalTolerance), s"Air unit did not reach $goal: $airPos")

  test("overlapping units fan out via local separation while staying in bounds"):
    val clumpPos: Vec2 = Vec2.fromInts(3, 10)
    val spawnCmds: Vector[PlayerCommand] =
      Vector.fill(ClumpCount)(PlayerCommand(Tick.Zero, player1, CommandPayload.SpawnUnit(groundKind, clumpPos)))

    val (finalState, _) = Simulation.runScript(freshState, rules, Map(Tick.Zero -> spawnCmds), ClumpSpreadTicks)
    val distinctPositions: Int = finalState.entities.values.map(_.transform.position).toSet.size
    assertEquals(distinctPositions, ClumpCount, "Expected all overlapping units to separate")
    finalState.entities.values.foreach: base =>
      val tile: TileCoord = walledMap.worldToTile(base.transform.position)
      assert(walledMap.isWalkable(tile), s"Unit pushed into blocked tile $tile")

  /** Spawns one unit for each of the first ids: at the given position, or out of the way if there is none. */
  private def spawnInIdOrder(kind: UnitKindId, positions: Vector[Option[Vec2]]): Vector[PlayerCommand] =
    positions.zipWithIndex.map: (position, i) =>
      val outOfTheWay: Vec2 = Vec2.fromInts(10 + i % 9, 2 + i / 9)
      PlayerCommand(Tick.Zero, player1, CommandPayload.SpawnUnit(kind, position.getOrElse(outOfTheWay)))
  end spawnInIdOrder

  /** Asserts that the units at `at` have moved apart, but not wandered off. */
  private def assertSettledAround(at: Vec2, state: GameState, ids: Vector[EntityId], clue: String): Unit =
    val positions: Vector[Vec2] = ids.map(id => state.entityOf(id).get.transform.position)
    positions.combinations(2).foreach: pair =>
      val distance: Fixed = pair(0).distanceTo(pair(1))
      assert(distance >= SettledDistance, s"$clue: only $distance apart")
    positions.foreach(pos => assert(pos.distanceTo(at) <= Fixed.fromInt(2), s"$clue: wandered off to $pos"))
  end assertSettledAround

  test("two idle units on the same spot, or too close to measure, move apart whatever their ids"):
    val at: Vec2 = Vec2.fromInts(4, 10)
    for
      kind <- Vector(groundKind, airKind)
      (dx, dy) <- Vector((0L, 0L), (1L, 0L), (0L, -250L), (3L, 4L), (255L, 255L), (256L, 0L))
      skippedIds <- 0 to 3
      idsBetween <- 0 to 3
    do
      val near: Vec2 = at + Vec2(Fixed.fromRaw(dx), Fixed.fromRaw(dy))
      val positions: Vector[Option[Vec2]] =
        Vector.fill(skippedIds)(None) ++ Vector(Some(at)) ++ Vector.fill(idsBetween)(None) :+ Some(near)
      val first: EntityId = EntityId(EntityId.First.value + skippedIds)
      val second: EntityId = EntityId(first.value + idsBetween + 1)

      val script: Map[Tick, Vector[PlayerCommand]] = Map(Tick.Zero -> spawnInIdOrder(kind, positions))
      val (finalState, _) = Simulation.runScript(freshState, rules, script, ClumpSpreadTicks)
      assertSettledAround(at, finalState, Vector(first, second), s"$kind, offset ($dx, $dy), ids $first and $second")

  test("a pile of idle units separates even if all of them are pushed along the same line"):
    val at: Vec2 = Vec2.fromInts(4, 10)
    // Units whose ids agree in bit 1 push each other along one diagonal only.
    val isInPile: Int => Boolean = i => ((EntityId.First.value + i) & 2) == 0
    val positions: Vector[Option[Vec2]] = Vector.tabulate(16)(i => Option.when(isInPile(i))(at))
    val pile: Vector[EntityId] =
      positions.indices.toVector.filter(isInPile).map(i => EntityId(EntityId.First.value + i))

    val script: Map[Tick, Vector[PlayerCommand]] = Map(Tick.Zero -> spawnInIdOrder(groundKind, positions))
    val (finalState, _) = Simulation.runScript(freshState, rules, script, PileSettleTicks)
    assertSettledAround(at, finalState, pile, s"pile of ${pile.size}")

  test("fast unit clamps final step to exact remaining distance without overshooting"):
    val start: Vec2 = Vec2.fromInts(3, 3)
    val offset: Fixed = Fixed.fromRatio(FastStepOffsetNum, FastStepOffsetDen)
    val target: Vec2 = Vec2(start.x + offset, start.y)

    val script: Map[Tick, Vector[PlayerCommand]] = Map(
      Tick(0L) -> Vector(PlayerCommand(Tick(0L), player1, CommandPayload.SpawnUnit(fastKind, start))),
      Tick(1L) -> Vector(
        PlayerCommand(
          Tick(1L),
          player1,
          CommandPayload.IssueOrder(Vector(EntityId.First), UnitOrder.MoveTo(target), queued = false),
        ),
      ),
    )

    val (afterStep, _) = Simulation.runScript(freshState, rules, script, FastStepTicks)
    val steppedPos: Vec2 = afterStep.entityOf(EntityId.First).get.transform.position
    assertEquals(steppedPos, target)

    val (afterSettle, _) = Simulation.runScript(freshState, rules, script, FastSettleTicks)
    assertEquals(afterSettle.entityOf(EntityId.First).get.transform.position, target)
    assertEquals(afterSettle.orders.get(EntityId.First.value), Some(OrderQueue.Empty))

  test("HoldPosition keeps a unit stationary and resists idle boids separation"):
    val overlapPos: Vec2 = Vec2.fromInts(3, 10)
    val holderId: EntityId = EntityId.First
    val neighborId: EntityId = holderId.next

    val script: Map[Tick, Vector[PlayerCommand]] = Map(
      Tick(0L) -> Vector(
        PlayerCommand(Tick(0L), player1, CommandPayload.SpawnUnit(groundKind, overlapPos)),
        PlayerCommand(Tick(0L), player1, CommandPayload.SpawnUnit(groundKind, overlapPos)),
      ),
      Tick(1L) -> Vector(
        PlayerCommand(
          Tick(1L),
          player1,
          CommandPayload.IssueOrder(Vector(holderId), UnitOrder.HoldPosition, queued = false),
        ),
      ),
    )

    val (afterHold, _) = Simulation.runScript(freshState, rules, script, 2L)
    val lockedPos: Vec2 = afterHold.entityOf(holderId).get.transform.position
    val (afterMoreTicks, _) = Simulation.runScript(afterHold, rules, Map.empty, ClumpSpreadTicks)

    assertEquals(afterMoreTicks.entityOf(holderId).get.transform.position, lockedPos)
    assertEquals(afterMoreTicks.velocities.get(holderId.value), Some(Vec2.Zero))
    assertEquals(afterMoreTicks.orders.get(holderId.value).flatMap(_.current), Some(UnitOrder.HoldPosition))
    assert(
      afterMoreTicks.entityOf(neighborId).get.transform.position.distanceTo(lockedPos) > Fixed.fromRatio(1L, 4L),
      "Expected free neighbor to separate away from HoldPosition unit",
    )

  test("Patrol cycles continuously between origin and target, and chains from Shift-queued waypoints"):
    val start: Vec2 = Vec2.fromInts(3, 10)
    val target: Vec2 = Vec2.fromInts(6, 10)
    val unitId: EntityId = EntityId.First

    val script: Map[Tick, Vector[PlayerCommand]] = Map(
      Tick(0L) -> Vector(PlayerCommand(Tick(0L), player1, CommandPayload.SpawnUnit(fastKind, start))),
      Tick(1L) -> Vector(
        PlayerCommand(
          Tick(1L),
          player1,
          CommandPayload.IssueOrder(Vector(unitId), UnitOrder.Patrol(target), queued = false),
        ),
      ),
    )

    // Tick 0 spawns, tick 1 issues Patrol(target, Some(start)) and steps; fastKind moves 0.5/tick -> 6 ticks per leg
    var current: GameState = freshState
    var sawReversedToStart: Boolean = false
    var sawReversedBackToTarget: Boolean = false
    var t: Long = 0L
    while t < 25L do
      val cmds: Vector[PlayerCommand] = script.getOrElse(current.tick, Vector.empty)
      val (next, _) = Simulation.step(current, cmds, rules)
      next.orders.get(unitId.value).flatMap(_.current) match
        case Some(UnitOrder.Patrol(tPos, Some(retPos))) if tPos == start && retPos == target =>
          sawReversedToStart = true
        case Some(UnitOrder.Patrol(tPos, Some(retPos))) if sawReversedToStart && tPos == target && retPos == start =>
          sawReversedBackToTarget = true
        case _ => ()
      current = next
      t += 1L

    assert(sawReversedToStart, "Expected Patrol to reverse from target back to start")
    assert(sawReversedBackToTarget, "Expected Patrol to reverse again from start back to target")

    // Shift-queued MoveTo(wpA) then Patrol(wpB) anchors returnPoint at wpA
    val wpA: Vec2 = Vec2.fromInts(5, 10)
    val wpB: Vec2 = Vec2.fromInts(7, 10)
    val queuedScript: Map[Tick, Vector[PlayerCommand]] = Map(
      Tick(0L) -> Vector(PlayerCommand(Tick(0L), player1, CommandPayload.SpawnUnit(fastKind, start))),
      Tick(1L) -> Vector(
        PlayerCommand(Tick(1L), player1, CommandPayload.IssueOrder(Vector(unitId), UnitOrder.MoveTo(wpA), false)),
        PlayerCommand(Tick(1L), player1, CommandPayload.IssueOrder(Vector(unitId), UnitOrder.Patrol(wpB), true)),
      ),
    )
    val (afterQueue, _) = Simulation.runScript(freshState, rules, queuedScript, 2L)
    assertEquals(
      afterQueue.orders.get(unitId.value).map(_.orders),
      Some(Vector(UnitOrder.MoveTo(wpA), UnitOrder.Patrol(wpB, Some(wpA)))),
    )

    // Degenerate patrol to own position stays stable with zero velocity
    val selfPatrolScript: Map[Tick, Vector[PlayerCommand]] = Map(
      Tick(0L) -> Vector(PlayerCommand(Tick(0L), player1, CommandPayload.SpawnUnit(fastKind, start))),
      Tick(1L) -> Vector(
        PlayerCommand(Tick(1L), player1, CommandPayload.IssueOrder(Vector(unitId), UnitOrder.Patrol(start), false)),
      ),
    )
    val (afterSelfPatrol, _) = Simulation.runScript(freshState, rules, selfPatrolScript, 6L)
    assertEquals(afterSelfPatrol.entityOf(unitId).get.transform.position, start)
    assertEquals(afterSelfPatrol.velocities.get(unitId.value), Some(Vec2.Zero))

  test("wide Tank (radius 0.75) smoothly clears top and bottom ramp corners without getting wedged"):
    val tankKind: UnitKindId = UnitKindId(4)
    val rampMap: StaticMap = StaticMap.fromBuilder(24, 20): (x, y) =>
      if x == 10 && (y < 7 || y > 12) then Tile.Wall
      else if x == 10 then Tile.rampAt(1)
      else if x > 10 then Tile.openAt(1)
      else Tile.Open

    val tankRules: GameRules = GameRules.fromSpecs(
      Seq(
        UnitSpec(
          kind = tankKind,
          name = "Tank",
          maxHp = Fixed.fromInt(160),
          moveSpeed = Fixed.fromInt(3),
          radius = Fixed.fromRatio(3L, 4L),
          supplyCost = 3,
          layer = MovementLayer.Ground,
        ),
      ),
      rampMap,
    )

    // Worst-case horizontal goals: flow field points strictly due east along the wall-adjacent edge rows (y=12 & y=7)
    val bottomStart: Vec2 = Vec2(Fixed.fromRatio(18L, 2L), Fixed.fromRatio(25L, 2L)) // (9.0, 12.5)
    val topStart: Vec2 = Vec2(Fixed.fromRatio(18L, 2L), Fixed.fromRatio(15L, 2L))    // (9.0, 7.5)
    val bottomGoal: Vec2 = Vec2(Fixed.fromRatio(37L, 2L), Fixed.fromRatio(25L, 2L))  // (18.5, 12.5)
    val topGoal: Vec2 = Vec2(Fixed.fromRatio(37L, 2L), Fixed.fromRatio(15L, 2L))     // (18.5, 7.5)
    val script: Map[Tick, Vector[PlayerCommand]] = Map(
      Tick(0L) -> Vector(
        PlayerCommand(Tick(0L), player1, CommandPayload.SpawnUnit(tankKind, bottomStart)),
        PlayerCommand(Tick(0L), player1, CommandPayload.SpawnUnit(tankKind, topStart)),
      ),
      Tick(1L) -> Vector(
        PlayerCommand(
          Tick(1L),
          player1,
          CommandPayload.IssueOrder(Vector(EntityId(1)), UnitOrder.MoveTo(bottomGoal), queued = false),
        ),
        PlayerCommand(
          Tick(1L),
          player1,
          CommandPayload.IssueOrder(Vector(EntityId(2)), UnitOrder.MoveTo(topGoal), queued = false),
        ),
      ),
    )

    val eastbound: Vector[(EntityId, Vec2)] = Vector(EntityId(1) -> Vec2.UnitX, EntityId(2) -> Vec2.UnitX)
    val finalState: GameState = runWallChecked(freshState, tankRules, script, 120L, eastbound)
    val p1: Vec2 = finalState.entityOf(EntityId(1)).get.transform.position
    val p2: Vec2 = finalState.entityOf(EntityId(2)).get.transform.position
    assert(p1.x > Fixed.fromInt(16), s"Bottom-edge tank got stuck near ramp corner at $p1")
    assert(p2.x > Fixed.fromInt(16), s"Top-edge tank got stuck near ramp corner at $p2")

    // Also test vertical corner slide through a horizontal wall gap (south-bound tanks at left/right edges)
    val horizRampMap: StaticMap = StaticMap.fromBuilder(20, 24): (x, y) =>
      if y == 10 && (x < 7 || x > 12) then Tile.Wall
      else Tile.Open
    val horizRules: GameRules = GameRules(tankRules.unitSpecs, horizRampMap)
    val leftStart: Vec2 = Vec2(Fixed.fromRatio(15L, 2L), Fixed.fromRatio(18L, 2L))  // (7.5, 9.0)
    val leftGoal: Vec2 = Vec2(Fixed.fromRatio(15L, 2L), Fixed.fromRatio(37L, 2L))   // (7.5, 18.5)
    val rightStart: Vec2 = Vec2(Fixed.fromRatio(25L, 2L), Fixed.fromRatio(18L, 2L)) // (12.5, 9.0)
    val rightGoal: Vec2 = Vec2(Fixed.fromRatio(25L, 2L), Fixed.fromRatio(37L, 2L))  // (12.5, 18.5)
    val horizScript: Map[Tick, Vector[PlayerCommand]] = Map(
      Tick(0L) -> Vector(
        PlayerCommand(Tick(0L), player1, CommandPayload.SpawnUnit(tankKind, leftStart)),
        PlayerCommand(Tick(0L), player1, CommandPayload.SpawnUnit(tankKind, rightStart)),
      ),
      Tick(1L) -> Vector(
        PlayerCommand(
          Tick(1L),
          player1,
          CommandPayload.IssueOrder(Vector(EntityId(1)), UnitOrder.MoveTo(leftGoal), queued = false),
        ),
        PlayerCommand(
          Tick(1L),
          player1,
          CommandPayload.IssueOrder(Vector(EntityId(2)), UnitOrder.MoveTo(rightGoal), queued = false),
        ),
      ),
    )
    val southbound: Vector[(EntityId, Vec2)] = Vector(EntityId(1) -> Vec2.UnitY, EntityId(2) -> Vec2.UnitY)
    val horizFinal: GameState = runWallChecked(freshState, horizRules, horizScript, 120L, southbound)
    val p3: Vec2 = horizFinal.entityOf(EntityId(1)).get.transform.position
    val p4: Vec2 = horizFinal.entityOf(EntityId(2)).get.transform.position
    assert(p3.y > Fixed.fromInt(16), s"Left-edge tank got stuck near horizontal wall corner at $p3")
    assert(p4.y > Fixed.fromInt(16), s"Right-edge tank got stuck near horizontal wall corner at $p4")

  test("fast wide unit pushing straight into a flat wall stops flush without sideways jumps"):
    // Speed 6 (0.3 tiles/tick) with radius 0.75 penetrates deep enough that the blocked target overlaps wall tiles
    // in BOTH neighboring rows; summing those offsets would wrongly push the unit along the wall.
    val fastWideKind: UnitKindId = UnitKindId(5)
    val wallX: Int = 10
    val flatWallMap: StaticMap = StaticMap.fromBuilder(20, 20): (x, _) =>
      if x == wallX then Tile.Wall else Tile.Open
    val fastWideRules: GameRules = GameRules.fromSpecs(
      Seq(
        UnitSpec(
          kind = fastWideKind,
          name = "FastWide",
          maxHp = Fixed.fromInt(100),
          moveSpeed = Fixed.fromInt(6),
          radius = Fixed.fromRatio(3L, 4L),
          supplyCost = 1,
          layer = MovementLayer.Ground,
        ),
      ),
      flatWallMap,
    )

    // Slightly above and below the row center, so the diagonal wall tiles overlap asymmetrically
    Seq(Fixed.fromRatio(211L, 20L), Fixed.fromRatio(213L, 20L)).foreach: startY => // 10.55, 10.65
      val start: Vec2 = Vec2(Fixed.fromInt(8), startY)
      val unreachableGoal: Vec2 = Vec2(Fixed.fromInt(15), startY) // solid wall column -> straight push
      val script: Map[Tick, Vector[PlayerCommand]] = Map(
        Tick(0L) -> Vector(PlayerCommand(Tick(0L), player1, CommandPayload.SpawnUnit(fastWideKind, start))),
        Tick(1L) -> Vector(
          PlayerCommand(
            Tick(1L),
            player1,
            CommandPayload.IssueOrder(Vector(EntityId.First), UnitOrder.MoveTo(unreachableGoal), queued = false),
          ),
        ),
      )

      var current: GameState = freshState
      var t: Long = 0L
      while t < 60L do
        val (next, _) = Simulation.step(current, script.getOrElse(current.tick, Vector.empty), fastWideRules)
        val pos: Vec2 = next.entityOf(EntityId.First).get.transform.position
        assertEquals(pos.y, startY, s"Unit slid sideways along a flat wall on tick ${next.tick.value}: $pos")
        assert(MovementPhase.canOccupy(pos, Fixed.fromRatio(3L, 4L), flatWallMap, next.dynamicBlocked))
        current = next
        t += 1L

      val finalX: Fixed = current.entityOf(EntityId.First).get.transform.position.x
      assert(finalX > Fixed.fromInt(wallX - 1), s"Expected unit to reach the wall, stopped at x=$finalX")

  test("wide unit on a direct (non-flow-field) path slides around a convex wall corner"):
    val tankKind: UnitKindId = UnitKindId(4)
    // Block with a convex corner at (10, 13); the full column x=20 seals off the goal so the unit steers directly
    val blockMap: StaticMap = StaticMap.fromBuilder(30, 20): (x, y) =>
      if x == 20 || (x >= 10 && x < 20 && y >= 13) then Tile.Wall else Tile.Open
    val blockRules: GameRules = GameRules.fromSpecs(
      Seq(
        UnitSpec(
          kind = tankKind,
          name = "Tank",
          maxHp = Fixed.fromInt(160),
          moveSpeed = Fixed.fromInt(3),
          radius = Fixed.fromRatio(3L, 4L),
          supplyCost = 3,
          layer = MovementLayer.Ground,
        ),
      ),
      blockMap,
    )
    val start: Vec2 = Vec2(Fixed.fromInt(4), Fixed.fromRatio(61L, 5L)) // (4.0, 12.2): line grazes corner at x~9.45
    val sealedGoal: Vec2 = Vec2(Fixed.fromInt(27), Fixed.fromRatio(27L, 2L)) // (27.0, 13.5)
    val script: Map[Tick, Vector[PlayerCommand]] = Map(
      Tick(0L) -> Vector(PlayerCommand(Tick(0L), player1, CommandPayload.SpawnUnit(tankKind, start))),
      Tick(1L) -> Vector(
        PlayerCommand(
          Tick(1L),
          player1,
          CommandPayload.IssueOrder(Vector(EntityId.First), UnitOrder.MoveTo(sealedGoal), queued = false),
        ),
      ),
    )
    val eastbound: Vector[(EntityId, Vec2)] = Vector(EntityId.First -> Vec2.UnitX)
    val finalState: GameState = runWallChecked(freshState, blockRules, script, 120L, eastbound)
    val pos: Vec2 = finalState.entityOf(EntityId.First).get.transform.position
    assert(pos.x > Fixed.fromInt(18), s"Tank got wedged on the convex corner at $pos")

  test("wide unit pressed into a concave wall corner settles instead of jittering"):
    val tankKind: UnitKindId = UnitKindId(4)
    val cornerMap: StaticMap = StaticMap.fromBuilder(20, 20): (x, y) =>
      if x == 10 || y == 10 then Tile.Wall else Tile.Open
    val cornerRules: GameRules = GameRules.fromSpecs(
      Seq(
        UnitSpec(
          kind = tankKind,
          name = "Tank",
          maxHp = Fixed.fromInt(160),
          moveSpeed = Fixed.fromInt(3),
          radius = Fixed.fromRatio(3L, 4L),
          supplyCost = 3,
          layer = MovementLayer.Ground,
        ),
      ),
      cornerMap,
    )
    val unreachableGoal: Vec2 = Vec2.fromInts(15, 15) // walled-off quadrant -> straight push into the corner
    val script: Map[Tick, Vector[PlayerCommand]] = Map(
      Tick(0L) -> Vector(PlayerCommand(Tick(0L), player1, CommandPayload.SpawnUnit(tankKind, Vec2.fromInts(8, 7)))),
      Tick(1L) -> Vector(
        PlayerCommand(
          Tick(1L),
          player1,
          CommandPayload.IssueOrder(Vector(EntityId.First), UnitOrder.MoveTo(unreachableGoal), queued = false),
        ),
      ),
    )
    val diagonal: Vector[(EntityId, Vec2)] = Vector(EntityId.First -> Vec2(Fixed.One, Fixed.One))
    val arrived: GameState = runWallChecked(freshState, cornerRules, script, 60L, diagonal)
    val settled: Vec2 = arrived.entityOf(EntityId.First).get.transform.position
    assert(settled.x > Fixed.fromInt(9) && settled.y > Fixed.fromInt(9), s"Expected unit in the corner, got $settled")

    val later: GameState = runWallChecked(arrived, cornerRules, script, 20L, diagonal)
    assertEquals(later.entityOf(EntityId.First).get.transform.position, settled)
    assert(later.velocities.get(EntityId.First.value).forall(_.isZero), "Settled unit still reports velocity")

  test("GameRules rejects moving ground units wider than UnitSpec.MaxGroundUnitRadius"):
    val tooWide: Fixed = UnitSpec.MaxGroundUnitRadius + Fixed.Epsilon
    def spec(moveSpeed: Fixed, layer: MovementLayer): UnitSpec =
      UnitSpec(UnitKindId(9), "Wide", Fixed.fromInt(100), moveSpeed, tooWide, 1, layer)
    end spec

    intercept[IllegalArgumentException](GameRules.fromSpecs(Seq(spec(Fixed.fromInt(3), MovementLayer.Ground))))
    intercept[IllegalArgumentException](GameRules(rules.unitSpecs.updated(9, spec(Fixed.One, MovementLayer.Ground))))
    // Stationary buildings and air units are exempt
    GameRules.fromSpecs(Seq(spec(Fixed.Zero, MovementLayer.Ground)))
    GameRules.fromSpecs(Seq(spec(Fixed.fromInt(3), MovementLayer.Air)))

  test("ground unit ordered deep into water reaches shore and runs queued orders while air flies over water"):
    val bayMap: StaticMap = StaticMap.fromBuilder(24, 24): (x, y) =>
      if x >= 12 && y <= 11 then Tile.Water
      else if x == 9 && y <= 15 then Tile.Wall
      else Tile.Open
    val bayRules: GameRules = GameRules.fromSpecs(rules.unitSpecs.values.toSeq, bayMap)
    val groundStart: Vec2 = Vec2.fromInts(3, 3)
    val airStart: Vec2 = Vec2.fromInts(3, 5)
    val deepWater: Vec2 = Vec2.fromInts(20, 2) // 9 tiles offshore
    val followUp: Vec2 = Vec2.fromInts(12, 16) // queued walkable point south of the bay
    val groundId: EntityId = EntityId.First
    val airId: EntityId = groundId.next

    val script: Map[Tick, Vector[PlayerCommand]] = Map(
      Tick(0L) -> Vector(
        PlayerCommand(Tick(0L), player1, CommandPayload.SpawnUnit(groundKind, groundStart)),
        PlayerCommand(Tick(0L), player1, CommandPayload.SpawnUnit(airKind, airStart)),
      ),
      Tick(1L) -> Vector(
        PlayerCommand(
          Tick(1L),
          player1,
          CommandPayload.IssueOrder(Vector(groundId, airId), UnitOrder.MoveTo(deepWater), queued = false),
        ),
        PlayerCommand(
          Tick(1L),
          player1,
          CommandPayload.IssueOrder(Vector(groundId), UnitOrder.MoveTo(followUp), queued = true),
        ),
      ),
    )

    val (finalState, _) = Simulation.runScript(freshState, bayRules, script, 320L)
    val groundPos: Vec2 = finalState.entityOf(groundId).get.transform.position
    val airPos: Vec2 = finalState.entityOf(airId).get.transform.position

    assert(
      groundPos.distanceTo(followUp) <= Fixed.fromInt(ArrivalTolerance),
      s"Ground unit should complete shore snap and reach queued $followUp, got $groundPos",
    )
    assertEquals(finalState.orders.get(groundId.value), Some(OrderQueue.Empty))
    assert(
      airPos.distanceTo(deepWater) <= Fixed.fromInt(ArrivalTolerance),
      s"Air unit should fly straight to $deepWater over water, got $airPos",
    )

  test("clicking a wall keeps a ground unit on its own side and patrol turns around there"):
    // Unit on the left of walledMap's vertical wall (x = 8, gap at y = 14) clicks the wall at (8, 3)
    val start: Vec2 = Vec2.fromInts(4, 3)
    val wallClick: Vec2 = Vec2.fromInts(8, 3)
    val followUp: Vec2 = Vec2.fromInts(3, 6)
    val unitId: EntityId = EntityId.First

    val moveScript: Map[Tick, Vector[PlayerCommand]] = Map(
      Tick(0L) -> Vector(PlayerCommand(Tick(0L), player1, CommandPayload.SpawnUnit(groundKind, start))),
      Tick(1L) -> Vector(
        PlayerCommand(
          Tick(1L),
          player1,
          CommandPayload.IssueOrder(Vector(unitId), UnitOrder.MoveTo(wallClick), queued = false),
        ),
        PlayerCommand(
          Tick(1L),
          player1,
          CommandPayload.IssueOrder(Vector(unitId), UnitOrder.MoveTo(followUp), queued = true),
        ),
      ),
    )
    var state: GameState = freshState
    for _ <- 0 until 80 do
      val cmds: Vector[PlayerCommand] = moveScript.getOrElse(state.tick, Vector.empty)
      state = Simulation.step(state, cmds, rules)._1
      state.entityOf(unitId).foreach: b =>
        assert(b.transform.position.x < Fixed.fromInt(8), s"Unit detoured past wall to ${b.transform.position}")
    val afterFollowUp: Vec2 = state.entityOf(unitId).get.transform.position
    assert(
      afterFollowUp.distanceTo(followUp) <= Fixed.fromInt(ArrivalTolerance),
      s"Expected queued follow-up $followUp after stopping on own side of wall, got $afterFollowUp",
    )
    assertEquals(state.orders.get(unitId.value), Some(OrderQueue.Empty))

    // Patrol to a wall reverses on the unit's own side and returns to origin
    val patrolScript: Map[Tick, Vector[PlayerCommand]] = Map(
      Tick(0L) -> Vector(PlayerCommand(Tick(0L), player1, CommandPayload.SpawnUnit(groundKind, start))),
      Tick(1L) -> Vector(
        PlayerCommand(
          Tick(1L),
          player1,
          CommandPayload.IssueOrder(Vector(unitId), UnitOrder.Patrol(wallClick), queued = false),
        ),
      ),
    )
    var patrolState: GameState = freshState
    var touchedWallSide: Boolean = false
    var reversedBack: Boolean = false
    for _ <- 0 until 90 do
      val cmds: Vector[PlayerCommand] = patrolScript.getOrElse(patrolState.tick, Vector.empty)
      patrolState = Simulation.step(patrolState, cmds, rules)._1
      patrolState.entityOf(unitId).foreach: b =>
        assert(b.transform.position.x < Fixed.fromInt(8), s"Patrol crossed wall to ${b.transform.position}")
        if b.transform.position.x >= Fixed.fromInt(7) then touchedWallSide = true
        if touchedWallSide && b.transform.position.x <= Fixed.fromInt(5) then reversedBack = true
    assert(touchedWallSide, "Patrol never approached wall")
    assert(reversedBack, "Patrol did not turn around at the wall")

  test("EmeraldAtoll rim click stays inside main base and corner-sea click completes queued order"):
    val rulesEA: GameRules = bluesky.core.scenario.EmeraldAtoll.rules
    val initial: GameState = bluesky.core.scenario.EmeraldAtoll.buildInitialState(0L)
    val p1: PlayerId = bluesky.core.scenario.EmeraldAtoll.Player1
    val marineId: EntityId = initial.entities.iterator
      .collectFirst { case (id, b) if b.owner == p1 && b.kind == UnitKinds.Marine => EntityId(id) }
      .get

    // 1. Click cliff rim (37, 10) from inside NW main base -> stays on high ground (elevation 1) and completes quickly
    val rimCmd: PlayerCommand = PlayerCommand(
      initial.tick,
      p1,
      CommandPayload.IssueOrder(Vector(marineId), UnitOrder.MoveTo(Vec2.fromInts(37, 10)), queued = false),
    )
    var rimState: GameState = initial
    for i <- 0 until 80 do
      val cmds: Vector[PlayerCommand] = if i == 0 then Vector(rimCmd) else Vector.empty
      rimState = Simulation.step(rimState, cmds, rulesEA)._1
      val pos: Vec2 = rimState.entityOf(marineId).get.transform.position
      val tile: TileCoord = rulesEA.map.worldToTile(pos)
      assertEquals(rulesEA.map.elevationAt(tile.x, tile.y), 1, s"Marine left main base to $tile on tick $i")
    assertEquals(rimState.orders.get(marineId.value), Some(OrderQueue.Empty))

    // 2. Order to corner sea (2, 2) + queued move to open tile (30, 30) -> completes sea order and reaches (30, 30)
    val queuedTarget: Vec2 = Vec2.fromInts(30, 30)
    val seaCmds: Vector[PlayerCommand] = Vector(
      PlayerCommand(
        initial.tick,
        p1,
        CommandPayload.IssueOrder(Vector(marineId), UnitOrder.MoveTo(Vec2.fromInts(2, 2)), queued = false),
      ),
      PlayerCommand(
        initial.tick,
        p1,
        CommandPayload.IssueOrder(Vector(marineId), UnitOrder.MoveTo(queuedTarget), queued = true),
      ),
    )
    val (afterSea, _) = Simulation.runScript(initial, rulesEA, Map(initial.tick -> seaCmds), 420L)
    val finalPos: Vec2 = afterSea.entityOf(marineId).get.transform.position
    assert(
      finalPos.distanceTo(queuedTarget) <= Fixed.fromInt(2),
      s"Marine stuck on corner sea instead of reaching queued $queuedTarget: $finalPos",
    )
    assertEquals(afterSea.orders.get(marineId.value), Some(OrderQueue.Empty))

  test("worker on the north edge of a 2x2 Supply Depot reaches a build site directly south of it"):
    val openMap: StaticMap = StaticMap.open(40, 40)
    val stdRules: GameRules = GameRules.fromSpecs(StandardUnits.Specs, openMap)
    val startState: GameState = GameState.initial(Seed, Vector(PlayerState(player1, 500, 0, 0, 100, 0)))
    val depotCenter: Vec2 = Vec2.fromInts(21, 19)
    val workerStart: Vec2 = Vec2.fromInts(21, 18)
    val buildAnchor: TileCoord = TileCoord(20, 20)
    val workerId: EntityId = EntityId.First.next

    val script: Map[Tick, Vector[PlayerCommand]] = Map(
      Tick(0L) -> Vector(
        PlayerCommand(Tick(0L), player1, CommandPayload.SpawnUnit(UnitKinds.SupplyDepot, depotCenter)),
        PlayerCommand(Tick(0L), player1, CommandPayload.SpawnUnit(UnitKinds.Worker, workerStart)),
      ),
      Tick(1L) -> Vector(
        PlayerCommand(
          Tick(1L),
          player1,
          CommandPayload.PlaceBuilding(workerId, UnitKinds.SupplyDepot, buildAnchor, queued = false),
        ),
      ),
    )

    val (afterRun, eventsA) = Simulation.runScript(startState, stdRules, script, 100L)
    val buildings: Vector[EntityId] = afterRun.buildings.getOrElse(player1.value, Vector.empty)
    assertEquals(buildings.size, 2, s"Worker at $workerStart did not start the depot at $buildAnchor within 100 ticks")
    assert(afterRun.dynamicBlocked.contains(openMap.indexOf(buildAnchor.x, buildAnchor.y)))

    // Determinism: running the exact same script twice yields identical StateHash and events
    val (afterReplay, eventsB) = Simulation.runScript(startState, stdRules, script, 100L)
    assertEquals(StateHash.compute(afterReplay), StateHash.compute(afterRun))
    assertEquals(eventsB, eventsA)

  test("units starting inside 2x2, 3x3 and 4x4 buildings exit cleanly, reach all four sides, and never re-enter"):
    val openMap: StaticMap = StaticMap.open(40, 40)
    val stdRules: GameRules = GameRules.fromSpecs(StandardUnits.Specs, openMap)
    val startState: GameState = GameState.initial(Seed, Vector(PlayerState(player1, 500, 0, 0, 100, 0)))
    val anchor: TileCoord = TileCoord(18, 18)
    val unitId: EntityId = EntityId.First.next
    val maxTicks: Long = 150L
    val buildingCases: Vector[(UnitKindId, Int, String)] = Vector(
      (UnitKinds.SupplyDepot, 2, "2x2"),
      (UnitKinds.Barracks, 3, "3x3"),
      (UnitKinds.CommandBase, 4, "4x4"),
    )

    buildingCases.foreach: (buildingKind, size, label) =>
      val footprint: Footprint = Footprint(anchor, size)
      val halfSpan: Fixed = Fixed.fromRatio(size.toLong, 2L)
      val cx: Fixed = Fixed.fromInt(anchor.x) + halfSpan
      val cy: Fixed = Fixed.fromInt(anchor.y) + halfSpan
      val center: Vec2 = Vec2(cx, cy)
      val offCenter: Vec2 = Vec2(cx - Fixed.fromRatio(7L, 20L), cy + Fixed.fromRatio(1L, 4L))
      val northEdge: Vec2 = Vec2(cx, Fixed.fromInt(anchor.y))
      val westEdge: Vec2 = Vec2(Fixed.fromInt(anchor.x), cy)
      val nwCorner: Vec2 = Vec2.fromInts(anchor.x, anchor.y)

      val starts: Vector[(String, Vec2)] = Vector(
        ("center", center),
        ("off-center", offCenter),
        ("north-edge", northEdge),
        ("west-edge", westEdge),
        ("nw-corner", nwCorner),
      )
      val targets: Vector[(String, Vec2)] = Vector(
        ("north", Vec2(cx, Fixed.fromInt(anchor.y - 4))),
        ("south", Vec2(cx, Fixed.fromInt(anchor.y + size + 4))),
        ("west", Vec2(Fixed.fromInt(anchor.x - 4), cy)),
        ("east", Vec2(Fixed.fromInt(anchor.x + size + 4), cy)),
      )

      for
        (startName, startPos) <- starts
        (sideName, target) <- targets
      do
        val clue: String = s"$label building, start=$startName ($startPos), target=$sideName ($target)"
        val script: Map[Tick, Vector[PlayerCommand]] = Map(
          Tick(0L) -> Vector(
            PlayerCommand(Tick(0L), player1, CommandPayload.SpawnUnit(buildingKind, center)),
            PlayerCommand(Tick(0L), player1, CommandPayload.SpawnUnit(UnitKinds.Worker, startPos)),
          ),
          Tick(1L) -> Vector(
            PlayerCommand(
              Tick(1L),
              player1,
              CommandPayload.IssueOrder(Vector(unitId), UnitOrder.MoveTo(target), queued = false),
            ),
          ),
        )

        var current: GameState = startState
        var leftBuilding: Boolean = false
        var t: Long = 0L
        while t < maxTicks && !(t > 1L && current.orders.get(unitId.value).forall(_.isEmpty)) do
          val (next, _) = Simulation.step(current, script.getOrElse(current.tick, Vector.empty), stdRules)
          next.entityOf(unitId).foreach: base =>
            val inBuilding: Boolean = footprint.contains(openMap.worldToTile(base.transform.position))
            if !inBuilding then leftBuilding = true
            else assert(!leftBuilding, s"$clue: re-entered building at ${base.transform.position} on tick $t")
          current = next
          t += 1L

        val finalPos: Vec2 = current.entityOf(unitId).get.transform.position
        assert(leftBuilding, s"$clue: never left building (at $finalPos)")
        assert(
          finalPos.distanceTo(target) <= Fixed.fromInt(ArrivalTolerance),
          s"$clue: did not reach target within $maxTicks ticks (at $finalPos)",
        )
        assertEquals(current.orders.get(unitId.value), Some(OrderQueue.Empty), clue)

  test("unit in the north half of a walled-in row of 2x2 depots exits south past the center"):
    val wallMap: StaticMap = StaticMap.fromBuilder(32, 32): (_, y) =>
      if y == 17 then Tile.Wall else Tile.Open
    val wallRules: GameRules = GameRules.fromSpecs(StandardUnits.Specs, wallMap)
    val startState: GameState = GameState.initial(Seed, Vector(PlayerState(player1, 500, 0, 0, 100, 0)))
    val unitId: EntityId = EntityId(4)
    val maxTicks: Long = 120L

    val starts: Vector[(String, Vec2)] = Vector(
      ("above-center", Vec2(Fixed.fromInt(21), Fixed.fromRatio(91L, 5L))),
      ("north-edge", Vec2.fromInts(21, 18)),
      ("off-center-nw", Vec2(Fixed.fromRatio(103L, 5L), Fixed.fromRatio(183L, 10L))),
    )
    val targets: Vector[(String, Vec2)] = Vector(
      ("south", Vec2.fromInts(21, 24)),
      ("south-west", Vec2.fromInts(16, 24)),
      ("south-east", Vec2.fromInts(26, 24)),
    )

    for
      (startName, startPos) <- starts
      (sideName, target) <- targets
    do
      val clue: String = s"depot row, start=$startName ($startPos), target=$sideName ($target)"
      val script: Map[Tick, Vector[PlayerCommand]] = Map(
        Tick(0L) -> Vector(
          PlayerCommand(Tick(0L), player1, CommandPayload.SpawnUnit(UnitKinds.SupplyDepot, Vec2.fromInts(19, 19))),
          PlayerCommand(Tick(0L), player1, CommandPayload.SpawnUnit(UnitKinds.SupplyDepot, Vec2.fromInts(21, 19))),
          PlayerCommand(Tick(0L), player1, CommandPayload.SpawnUnit(UnitKinds.SupplyDepot, Vec2.fromInts(23, 19))),
          PlayerCommand(Tick(0L), player1, CommandPayload.SpawnUnit(UnitKinds.Worker, startPos)),
        ),
        Tick(1L) -> Vector(
          PlayerCommand(
            Tick(1L),
            player1,
            CommandPayload.IssueOrder(Vector(unitId), UnitOrder.MoveTo(target), queued = false),
          ),
        ),
      )

      var current: GameState = startState
      var leftRow: Boolean = false
      var t: Long = 0L
      while t < maxTicks && !(t > 1L && current.orders.get(unitId.value).forall(_.isEmpty)) do
        val (next, _) = Simulation.step(current, script.getOrElse(current.tick, Vector.empty), wallRules)
        next.entityOf(unitId).foreach: base =>
          val tile: TileCoord = wallMap.worldToTile(base.transform.position)
          val inRow: Boolean = next.dynamicBlocked.contains(wallMap.indexOf(tile.x, tile.y))
          if !inRow then leftRow = true
          else assert(!leftRow, s"$clue: re-entered depot row at ${base.transform.position} on tick $t")
        current = next
        t += 1L

      val finalPos: Vec2 = current.entityOf(unitId).get.transform.position
      assert(leftRow, s"$clue: never left depot row (at $finalPos)")
      assert(
        finalPos.distanceTo(target) <= Fixed.fromInt(ArrivalTolerance),
        s"$clue: did not reach target within $maxTicks ticks (at $finalPos)",
      )
      assertEquals(current.orders.get(unitId.value), Some(OrderQueue.Empty), clue)

  test("idle unit inside a building without an order is still pushed out by separation"):
    val openMap: StaticMap = StaticMap.open(40, 40)
    val stdRules: GameRules = GameRules.fromSpecs(StandardUnits.Specs, openMap)
    val startState: GameState = GameState.initial(Seed, Vector(PlayerState(player1, 500, 0, 0, 100, 0)))
    val depotFootprint: Footprint = Footprint(TileCoord(20, 18), 2)
    val workerId: EntityId = EntityId.First.next

    val script: Map[Tick, Vector[PlayerCommand]] = Map(
      Tick(0L) -> Vector(
        PlayerCommand(Tick(0L), player1, CommandPayload.SpawnUnit(UnitKinds.SupplyDepot, Vec2.fromInts(21, 19))),
        PlayerCommand(
          Tick(0L),
          player1,
          CommandPayload.SpawnUnit(UnitKinds.Worker, Vec2(Fixed.fromInt(21), Fixed.fromRatio(37L, 2L))),
        ),
      ),
    )

    val (afterIdle, _) = Simulation.runScript(startState, stdRules, script, 60L)
    val pos: Vec2 = afterIdle.entityOf(workerId).get.transform.position
    assert(
      !depotFootprint.contains(openMap.worldToTile(pos)),
      s"Idle unit was not pushed out of depot footprint: $pos",
    )

  /** Spawns tanks of `StandardUnits` and gives them all the same order on the next tick. */
  private def orderTanks(start: GameState, rules: GameRules, spots: Vector[Vec2], order: UnitOrder): GameState =
    val spawns: Vector[PlayerCommand] =
      spots.map(at => PlayerCommand(start.tick, player1, CommandPayload.SpawnUnit(UnitKinds.ArtilleryTank, at)))
    val (spawned, _) = Simulation.step(start, spawns, rules)
    val tanks: Vector[EntityId] = tankIds(spawned)
    val command: PlayerCommand =
      PlayerCommand(spawned.tick, player1, CommandPayload.IssueOrder(tanks, order, queued = false))
    Simulation.step(spawned, Vector(command), rules)._1
  end orderTanks

  private def tankIds(state: GameState): Vector[EntityId] =
    state.entities.iterator
      .collect { case (rawId, base) if base.kind == UnitKinds.ArtilleryTank => EntityId(rawId) }
      .toVector
  end tankIds

  private def idleCount(state: GameState, ids: Vector[EntityId]): Int =
    ids.count(id => state.orders.get(id.value).forall(_.isEmpty))
  end idleCount

  /** Steps until at least `count` of `ids` have no order left, for at most `maxTicks`. */
  private def runUntilIdle(
    start: GameState,
    rules: GameRules,
    ids: Vector[EntityId],
    count: Int,
    maxTicks: Int,
  ): GameState =
    var current: GameState = start
    var ticks: Int = 0
    while idleCount(current, ids) < count do
      assert(ticks < maxTicks, s"Only ${idleCount(current, ids)} of $count units have arrived after $maxTicks ticks")
      current = Simulation.step(current, Vector.empty, rules)._1
      ticks += 1
    current
  end runUntilIdle

  private val openTankRules: GameRules =
    GameRules.fromSpecs(StandardUnits.Specs, StaticMap.fromBuilder(50, 40)((_, _) => Tile.Open))

  // Three columns of four tanks that do not touch each other
  private val tankBlock: Vector[Vec2] =
    Vector.tabulate(12): i =>
      Vec2(Fixed.fromRatio(20L + (i / 4) * 17L, 10L), Fixed.fromRatio(170L + (i % 4) * 17L, 10L))

  test("a group of tanks sent to one spot comes to rest soon after the first one gets there"):
    val target: Vec2 = Vec2.fromInts(20, 20)
    for order <- Vector(UnitOrder.MoveTo(target), UnitOrder.AttackMove(target)) do
      val start: GameState = orderTanks(freshState, openTankRules, tankBlock, order)
      val tanks: Vector[EntityId] = tankIds(start)
      val firstArrived: GameState = runUntilIdle(start, openTankRules, tanks, 1, 200)
      val allArrived: GameState = runUntilIdle(firstArrived, openTankRules, tanks, tanks.size, 10)
      val (settled, _) = Simulation.runScript(allArrived, openTankRules, Map.empty, 60L)
      val (later, _) = Simulation.runScript(settled, openTankRules, Map.empty, 20L)

      tanks.foreach: id =>
        val at: Vec2 = settled.entityOf(id).get.transform.position
        assert(at.distanceTo(target) <= Fixed.fromInt(7), s"$order: $id stayed behind at $at")
        val drift: Fixed = later.entityOf(id).get.transform.position.distanceTo(at)
        assert(drift <= Fixed.fromRatio(1L, 10L), s"$order: $id is still moving, by $drift in 20 ticks")

  test("tanks sent to a spot too close to the edge of the map finish their order, alone and as a group"):
    val corner: Vec2 = Vec2(Fixed.fromRatio(499L, 10L), Fixed.fromRatio(399L, 10L))
    for spots <- Vector(tankBlock.take(1), tankBlock) do
      val start: GameState = orderTanks(freshState, openTankRules, spots, UnitOrder.MoveTo(corner))
      runUntilIdle(start, openTankRules, tankIds(start), spots.size, 500)

  test("four tanks sent to the rim of the main base all finish their order"):
    val atollRules: GameRules = bluesky.core.scenario.EmeraldAtoll.rules
    val atoll: GameState = bluesky.core.scenario.EmeraldAtoll.buildInitialState(0L)
    val spots: Vector[Vec2] = Vector.tabulate(4)(i => Vec2.fromInts(22 + i, 24))
    val start: GameState = orderTanks(atoll, atollRules, spots, UnitOrder.MoveTo(Vec2.fromInts(37, 10)))
    runUntilIdle(start, atollRules, tankIds(start), spots.size, 400)

  test("tanks sent to where another one holds its position stop around it"):
    val target: Vec2 = Vec2.fromInts(20, 20)
    val holder: EntityId = EntityId.First

    val spawnHolder: PlayerCommand =
      PlayerCommand(Tick.Zero, player1, CommandPayload.SpawnUnit(UnitKinds.ArtilleryTank, target))
    val (holding, _) = Simulation.step(freshState, Vector(spawnHolder), openTankRules)
    val moving: GameState = orderTanks(holding, openTankRules, tankBlock.take(4), UnitOrder.MoveTo(target))
    val hold: PlayerCommand = PlayerCommand(
      moving.tick,
      player1,
      CommandPayload.IssueOrder(Vector(holder), UnitOrder.HoldPosition, queued = false),
    )
    val (start, _) = Simulation.step(moving, Vector(hold), openTankRules)
    val others: Vector[EntityId] = tankIds(start).filterNot(_ == holder)
    val arrived: GameState = runUntilIdle(start, openTankRules, others, others.size, 200)
    assertEquals(arrived.entityOf(holder).get.transform.position, target)

  test("a unit that only passes parked units on its way does not finish early"):
    val target: Vec2 = Vec2.fromInts(20, 20)
    // The first tank gets the order. The others are parked right in its way, the last one just short of the target.
    val spots: Vector[Vec2] = Vector(4, 10, 12, 18).map(x => Vec2.fromInts(x, 20))
    val spawns: Vector[PlayerCommand] =
      spots.map(at => PlayerCommand(Tick.Zero, player1, CommandPayload.SpawnUnit(UnitKinds.ArtilleryTank, at)))
    val (spawned, _) = Simulation.step(freshState, spawns, openTankRules)
    val mover: Vector[EntityId] = Vector(EntityId.First)
    val move: PlayerCommand =
      PlayerCommand(spawned.tick, player1, CommandPayload.IssueOrder(mover, UnitOrder.MoveTo(target), queued = false))
    val (start, _) = Simulation.step(spawned, Vector(move), openTankRules)
    val arrived: GameState = runUntilIdle(start, openTankRules, mover, 1, 400)
    val at: Vec2 = arrived.entityOf(EntityId.First).get.transform.position
    assert(at.distanceTo(target) <= Fixed.Half, s"Stopped early at $at")

  private val gapMap: StaticMap =
    StaticMap.fromBuilder(50, 40)((x, y) => if (x == 25 || x == 26) && (y < 18 || y > 21) then Tile.Wall else Tile.Open)
  private val gapRules: GameRules = GameRules.fromSpecs(StandardUnits.Specs, gapMap)

  // Close enough to each other to fill the gap in `gapMap`
  private val gapGuards: Vector[Vec2] =
    Vector.tabulate(5)(i => Vec2(Fixed.fromRatio(51L, 2L), Fixed.fromRatio(184L + i * 8L, 10L)))

  // 6 x 6 marines that touch each other, around (20, 20.5)
  private val marineBlock: Vector[Vec2] = Vector.tabulate(36): i =>
    Vec2(Fixed.fromRatio(180L + (i % 6) * 8L, 10L), Fixed.fromRatio(185L + (i / 6) * 8L, 10L))

  /** Spawns parked marines and `movers`, and sends the movers to `target`. Returns the ids of both groups. */
  private def sendPast(
    rules: GameRules,
    marines: Vector[Vec2],
    isHolding: Boolean,
    movers: Vector[(UnitKindId, Vec2)],
    target: Vec2,
  ): (GameState, Vector[EntityId], Vector[EntityId]) =
    val spawns: Vector[PlayerCommand] = (marines.map(UnitKinds.Marine -> _) ++ movers).map: (kind, at) =>
      PlayerCommand(Tick.Zero, player1, CommandPayload.SpawnUnit(kind, at))
    val (spawned, _) = Simulation.step(freshState, spawns, rules)
    val (parked, moving) = spawned.entities.keysIterator.map(EntityId(_)).toVector.splitAt(marines.size)
    val move: CommandPayload = CommandPayload.IssueOrder(moving, UnitOrder.MoveTo(target), queued = false)
    val hold: CommandPayload = CommandPayload.IssueOrder(parked, UnitOrder.HoldPosition, queued = false)
    val orders: Vector[PlayerCommand] =
      (if isHolding then Vector(hold, move) else Vector(move)).map(PlayerCommand(spawned.tick, player1, _))
    (Simulation.step(spawned, orders, rules)._1, parked, moving)
  end sendPast

  /** Puts a mineral patch at `mineral` and sends `worker` there. */
  private def sendToHarvest(state: GameState, rules: GameRules, worker: EntityId, mineral: Vec2): GameState =
    val spawn: CommandPayload = CommandPayload.SpawnResourceNode(ResourceKind.Minerals, mineral, 500)
    val (withMineral, _) = Simulation.step(state, Vector(PlayerCommand(state.tick, player1, spawn)), rules)
    val mineralId: EntityId = EntityId(withMineral.resources.keysIterator.next())
    val gather: CommandPayload =
      CommandPayload.IssueOrder(Vector(worker), UnitOrder.Gather(mineralId), queued = false)
    Simulation.step(withMineral, Vector(PlayerCommand(withMineral.tick, player1, gather)), rules)._1
  end sendToHarvest

  private def positionOf(state: GameState, id: EntityId): Vec2 = state.entityOf(id).get.transform.position

  /** Steps until all `moving` units have no order left. Asserts that they never overlap the `holding` units, and that
    * these stay where they are.
    */
  private def runPastHolding(
    start: GameState,
    rules: GameRules,
    holding: Vector[EntityId],
    moving: Vector[EntityId],
    maxTicks: Int,
  ): GameState =
    var current: GameState = start
    var ticks: Int = 0
    while idleCount(current, moving) < moving.size do
      assert(ticks < maxTicks, s"${moving.size - idleCount(current, moving)} units are still on their way")
      current = Simulation.step(current, Vector.empty, rules)._1
      ticks += 1
      for
        holder <- holding
        mover <- moving
      do
        val gap: Fixed = positionOf(current, mover).distanceTo(positionOf(current, holder))
        val minGap: Fixed =
          current.entityOf(mover).get.transform.radius + current.entityOf(holder).get.transform.radius
        assert(gap >= minGap - Fixed.fromRatio(1L, 100L), s"$mover overlaps $holder on tick ${current.tick.value}")
    holding.foreach(id => assertEquals(positionOf(current, id), positionOf(start, id)))
    current
  end runPastHolding

  test("two units sent to a spot right between them come to rest there side by side"):
    val target: Vec2 = Vec2.fromInts(20, 20)
    val (left, right) =
      (Vec2(Fixed.fromRatio(37L, 2L), Fixed.fromInt(30)), Vec2(Fixed.fromRatio(43L, 2L), Fixed.fromInt(30)))
    for other <- Vector(UnitKinds.ArtilleryTank, UnitKinds.Worker) do
      val movers: Vector[(UnitKindId, Vec2)] = Vector(UnitKinds.ArtilleryTank -> left, other -> right)
      val (start, _, moving) = sendPast(openTankRules, Vector.empty, isHolding = false, movers, target)
      val arrived: GameState = runUntilIdle(start, openTankRules, moving, moving.size, 90)
      val (settled, _) = Simulation.runScript(arrived, openTankRules, Map.empty, 20L)
      val (later, _) = Simulation.runScript(settled, openTankRules, Map.empty, 20L)
      moving.foreach: id =>
        val at: Vec2 = positionOf(settled, id)
        assert(at.distanceTo(target) <= Fixed.fromRatio(5L, 4L), s"$id stopped too far away, at $at")
        val drift: Fixed = positionOf(later, id).distanceTo(at)
        assert(drift <= Fixed.fromRatio(1L, 10L), s"$id is still moving, by $drift in 20 ticks")

  test("a unit that is touched from behind by another one still goes all the way to the target of both"):
    val y: Fixed = Fixed.fromRatio(41L, 2L)
    val target: Vec2 = Vec2(Fixed.fromRatio(41L, 2L), y)
    // Two tanks in single file that touch each other all the way
    val spots: Vector[Vec2] = Vector(Vec2(Fixed.fromInt(10), y), Vec2(Fixed.fromRatio(17L, 2L), y))
    val (start, _, moving) =
      sendPast(openTankRules, Vector.empty, isHolding = false, spots.map(UnitKinds.ArtilleryTank -> _), target)
    val leader: EntityId = moving.head
    val arrived: GameState = runUntilIdle(start, openTankRules, Vector(leader), 1, 90)
    val at: Vec2 = positionOf(arrived, leader)
    assert(at.distanceTo(target) <= Fixed.fromRatio(1L, 4L), s"The first tank stopped early at $at")
    runUntilIdle(arrived, openTankRules, moving, moving.size, 20)

  test("a tank keeps its course through its own parked marines, which make way for it"):
    val startAt: Vec2 = Vec2(Fixed.fromInt(8), Fixed.fromRatio(41L, 2L))
    val target: Vec2 = Vec2(Fixed.fromRatio(65L, 2L), startAt.y)
    val (start, marines, tank) =
      sendPast(openTankRules, marineBlock, isHolding = false, Vector(UnitKinds.ArtilleryTank -> startAt), target)
    var current: GameState = start
    var ticks: Int = 0
    // 24.5 tiles at 0.15 tiles per tick take 164 ticks.
    while idleCount(current, tank) == 0 do
      assert(ticks < 175, "The tank is held up")
      val at: Vec2 = positionOf(current, tank.head)
      assert((at.y - startAt.y).abs <= Fixed.fromRatio(1L, 10L), s"The tank is pushed off course to $at")
      marines.foreach: id =>
        val distance: Fixed = positionOf(current, id).distanceTo(at)
        assert(distance >= Fixed.fromRatio(3L, 4L), s"$id does not make way: $distance")
      current = Simulation.step(current, Vector.empty, openTankRules)._1
      ticks += 1
    marines.foreach: id =>
      val moved: Fixed = positionOf(current, id).distanceTo(positionOf(start, id))
      assert(moved <= Fixed.fromInt(2), s"$id was moved by $moved")

  test("units walk around units that hold their position"):
    val target: Vec2 = Vec2(Fixed.fromRatio(65L, 2L), Fixed.fromRatio(41L, 2L))
    val at: Vec2 = Vec2(Fixed.fromInt(8), target.y)
    for kind <- Vector(UnitKinds.ArtilleryTank, UnitKinds.Marine) do
      val (start, holding, moving) = sendPast(openTankRules, marineBlock, isHolding = true, Vector(kind -> at), target)
      val arrived: GameState = runPastHolding(start, openTankRules, holding, moving, 250)
      assert(positionOf(arrived, moving.head).distanceTo(target) <= Fixed.Half, s"$kind did not arrive")

  test("a marine fits through a loose line of units that hold their position, a tank walks around it"):
    val target: Vec2 = Vec2(Fixed.fromRatio(65L, 2L), Fixed.fromRatio(41L, 2L))
    val at: Vec2 = Vec2(Fixed.fromInt(8), target.y)
    val line: Vector[Vec2] =
      Vector.tabulate(8)(i => Vec2(target.x - Fixed.fromInt(12), Fixed.fromRatio(25L + 4L * i, 2L)))
    for (kind, isGoingAround) <- Vector(UnitKinds.Marine -> false, UnitKinds.ArtilleryTank -> true) do
      val (start, holding, moving) = sendPast(openTankRules, line, isHolding = true, Vector(kind -> at), target)
      val atLine: GameState =
        Iterator
          .iterate(start)(Simulation.step(_, Vector.empty, openTankRules)._1)
          .take(300)
          .find(state => positionOf(state, moving.head).x >= line.head.x)
          .getOrElse(fail(s"$kind does not get past the line"))
      val y: Fixed = positionOf(atLine, moving.head).y
      assertEquals(y < line.head.y || y > line.last.y, isGoingAround, s"$kind passes the line at $y")
      val arrived: GameState = runPastHolding(start, openTankRules, holding, moving, 300)
      assert(positionOf(arrived, moving.head).distanceTo(target) <= Fixed.Half, s"$kind did not arrive")

  test("units stop in front of units that hold their position when there is no way around them"):
    val target: Vec2 = Vec2(Fixed.fromInt(35), Fixed.fromRatio(41L, 2L))
    for (kind, count) <- Vector(UnitKinds.ArtilleryTank -> 1, UnitKinds.ArtilleryTank -> 6, UnitKinds.Marine -> 12) do
      val movers: Vector[(UnitKindId, Vec2)] = Vector.tabulate(count): i =>
        kind -> Vec2(Fixed.fromRatio(150L - (i / 3) * 17L, 10L), Fixed.fromRatio(183L + (i % 3) * 17L, 10L))
      val (start, holding, moving) = sendPast(gapRules, gapGuards, isHolding = true, movers, target)
      val stopped: GameState = runPastHolding(start, gapRules, holding, moving, 200)
      val (settled, _) = Simulation.runScript(stopped, gapRules, Map.empty, 60L)
      val (later, _) = Simulation.runScript(settled, gapRules, Map.empty, 20L)
      moving.foreach: id =>
        val x: Fixed = positionOf(settled, id).x
        assert(x > Fixed.fromInt(17) && x < gapGuards.head.x, s"$count x $kind: $id stopped at $x")
        val drift: Fixed = positionOf(later, id).distanceTo(positionOf(settled, id))
        assert(drift <= Fixed.fromRatio(1L, 10L), s"$count x $kind: $id is still moving, by $drift in 20 ticks")

  test("a tank shut in by units that hold their position walks up to them before it gives up"):
    val center: Vec2 = Vec2(Fixed.fromInt(20), Fixed.fromRatio(41L, 2L))
    // A square of 7 x 7 marines that touch each other, without those inside. The tank has 1.275 tiles to each side.
    val fence: Vector[Vec2] =
      for
        x <- Vector.range(-3, 4)
        y <- Vector.range(-3, 4)
        if x.abs == 3 || y.abs == 3
      yield center + Vec2(Fixed.fromRatio(x * 8L, 10L), Fixed.fromRatio(y * 8L, 10L))
    for
      direction <- Vector(Vec2.UnitX, -Vec2.UnitX, Vec2.UnitY, -Vec2.UnitY)
      // From the middle, and from the side opposite to its target
      startAt <- Vector(center, center - direction * Fixed.fromRatio(6L, 5L))
    do
      val target: Vec2 = center + direction * Fixed.fromInt(10)
      val (start, holding, moving) =
        sendPast(openTankRules, fence, isHolding = true, Vector(UnitKinds.ArtilleryTank -> startAt), target)
      val (underway, _) = Simulation.runScript(start, openTankRules, Map.empty, 9L)
      assertEquals(idleCount(underway, moving), 0, s"The tank gives up at once on its way to $target")
      val stopped: GameState = runPastHolding(start, openTankRules, holding, moving, 60)
      val offset: Vec2 = positionOf(stopped, moving.head) - center
      assert(offset.dot(direction) >= Fixed.One, s"The tank stops at $offset on its way to $target")

  test("units sent to where another one holds its position still walk around all others that do"):
    val target: Vec2 = Vec2(Fixed.fromRatio(77L, 2L), Fixed.fromRatio(41L, 2L))
    val at: Vec2 = Vec2(Fixed.fromInt(14), target.y)
    // A short line across the way, and one unit on the target
    val holders: Vector[Vec2] = gapGuards.map(_ + Vec2.UnitX) :+ target
    for kind <- Vector(UnitKinds.ArtilleryTank, UnitKinds.Marine) do
      val (start, holding, moving) = sendPast(openTankRules, holders, isHolding = true, Vector(kind -> at), target)
      val stopped: GameState = runPastHolding(start, openTankRules, holding, moving, 250)
      val distance: Fixed = positionOf(stopped, moving.head).distanceTo(target)
      assert(distance <= Fixed.fromInt(2), s"$kind stops $distance tiles from its target")

  test("the routes around holding units are forgotten once nobody holds their position any more"):
    val target: Vec2 = Vec2(Fixed.fromRatio(65L, 2L), Fixed.fromRatio(41L, 2L))
    val at: Vec2 = Vec2(Fixed.fromInt(8), target.y)
    val (start, holding, _) =
      sendPast(openTankRules, marineBlock, isHolding = true, Vector(UnitKinds.ArtilleryTank -> at), target)
    val stop: CommandPayload = CommandPayload.IssueOrder(holding, UnitOrder.MoveTo(at), queued = false)
    val (released, _) = Simulation.step(start, Vector(PlayerCommand(start.tick, player1, stop)), openTankRules)
    def cachesAround(state: GameState): Int =
      state.flowFieldCaches.keysIterator.count(!RouteKey.fromRaw(_).isDirect)
    end cachesAround
    assert(cachesAround(start) > 0)
    assertEquals(cachesAround(released), 0)

  test("a harvesting worker passes through units that hold their position"):
    val mineral: Vec2 = Vec2(Fixed.fromInt(35), Fixed.fromRatio(41L, 2L))
    val at: Vec2 = Vec2(Fixed.fromInt(15), mineral.y)
    val (start, holding, worker) =
      sendPast(gapRules, gapGuards, isHolding = true, Vector(UnitKinds.Worker -> at), target = at)
    val (gathering, _) =
      Simulation.runScript(sendToHarvest(start, gapRules, worker.head, mineral), gapRules, Map.empty, 199L)
    assert(positionOf(gathering, worker.head).x > Fixed.fromInt(30), "The worker is held up")
    holding.foreach(id => assertEquals(positionOf(gathering, id), positionOf(start, id)))

  test("units that hold their position do not change the way of a harvesting worker, whoever they belong to"):
    val unarmedRules: GameRules = GameRules.fromSpecs(StandardUnits.Specs.map(_.copy(weapon = None)), gapMap)
    val mineral: Vec2 = Vec2.fromInts(35, 5)
    val at: Vec2 = Vec2(Fixed.fromInt(8), Fixed.fromRatio(41L, 2L))
    // The marine far away from the others needs routes around the holding ones, so there are some.
    val movers: Vector[(UnitKindId, Vec2)] =
      Vector(UnitKinds.Worker -> at, UnitKinds.Marine -> Vec2.fromInts(4, 36))
    def wayPast(isHolding: Boolean, owner: PlayerId): Vector[Vec2] =
      val (start, marines, moving) =
        sendPast(unarmedRules, marineBlock, isHolding, movers, target = Vec2.fromInts(45, 36))
      val entities: IntMap[EntityBase] = marines.foldLeft(start.entities): (acc, id) =>
        acc.updated(id.value, acc(id.value).copy(owner = owner))
      val sent: GameState = sendToHarvest(start.copy(entities = entities), unarmedRules, moving.head, mineral)
      Vector
        .iterate(sent, 300)(Simulation.step(_, Vector.empty, unarmedRules)._1)
        .map(positionOf(_, moving.head))
    end wayPast
    val way: Vector[Vec2] = wayPast(isHolding = false, player1)
    assert(way.last.distanceTo(mineral) <= Fixed.fromInt(2), s"The worker only gets to ${way.last}")
    assertEquals(wayPast(isHolding = true, player1), way)
    assertEquals(wayPast(isHolding = true, PlayerId(2)), way)
end MovementSuite
