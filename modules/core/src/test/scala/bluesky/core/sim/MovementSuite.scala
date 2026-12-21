package bluesky.core.sim

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.*
import bluesky.core.world.{ StaticMap, Tile }
import munit.FunSuite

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
  private inline val ArrivalTolerance = 1
  private inline val FastStepOffsetNum = 3L
  private inline val FastStepOffsetDen = 8L
  private inline val FastStepTicks = 2L
  private inline val FastSettleTicks = 3L

  private val player1: PlayerId = PlayerId(1)
  private val groundKind: UnitKindId = UnitKindId(1)
  private val airKind: UnitKindId = UnitKindId(2)
  private val fastKind: UnitKindId = UnitKindId(3)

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
    assert(distinctPositions > 1, "Expected overlapping units to separate into distinct positions")
    finalState.entities.values.foreach: base =>
      val tile: TileCoord = walledMap.worldToTile(base.transform.position)
      assert(walledMap.isWalkable(tile), s"Unit pushed into blocked tile $tile")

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

    val (finalState, _) = Simulation.runScript(freshState, tankRules, script, 120L)
    val p1: Vec2 = finalState.entityOf(EntityId(1)).get.transform.position
    val p2: Vec2 = finalState.entityOf(EntityId(2)).get.transform.position
    assert(p1.x > Fixed.fromInt(16), s"Bottom-edge tank got stuck near ramp corner at $p1")
    assert(p2.x > Fixed.fromInt(16), s"Top-edge tank got stuck near ramp corner at $p2")

    // Also test vertical corner slide through a horizontal wall gap (south-bound tank at left/right edges)
    val horizRampMap: StaticMap = StaticMap.fromBuilder(20, 24): (x, y) =>
      if y == 10 && (x < 7 || x > 12) then Tile.Wall
      else Tile.Open
    val horizRules: GameRules = GameRules(tankRules.unitSpecs, horizRampMap)
    val leftStart: Vec2 = Vec2(Fixed.fromRatio(15L, 2L), Fixed.fromRatio(18L, 2L))  // (7.5, 9.0)
    val leftGoal: Vec2 = Vec2(Fixed.fromRatio(15L, 2L), Fixed.fromRatio(37L, 2L))   // (7.5, 18.5)
    val horizScript: Map[Tick, Vector[PlayerCommand]] = Map(
      Tick(0L) -> Vector(PlayerCommand(Tick(0L), player1, CommandPayload.SpawnUnit(tankKind, leftStart))),
      Tick(1L) -> Vector(
        PlayerCommand(
          Tick(1L),
          player1,
          CommandPayload.IssueOrder(Vector(EntityId(1)), UnitOrder.MoveTo(leftGoal), queued = false),
        ),
      ),
    )
    val (horizFinal, _) = Simulation.runScript(freshState, horizRules, horizScript, 120L)
    val p3: Vec2 = horizFinal.entityOf(EntityId(1)).get.transform.position
    assert(p3.y > Fixed.fromInt(16), s"Vertical-moving tank got stuck near horizontal wall corner at $p3")

end MovementSuite
