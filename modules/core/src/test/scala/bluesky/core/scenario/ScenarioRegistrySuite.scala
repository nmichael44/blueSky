package bluesky.core.scenario

import bluesky.core.math.Vec2
import bluesky.core.model.*
import bluesky.core.sim.{ GameEvent, Placement, Simulation, StateHash }
import munit.FunSuite

final class ScenarioRegistrySuite extends FunSuite:
  private inline val SampleSeed = 4242L
  private inline val UnknownPlayerRaw = 99

  test("ScenarioRegistry resolves default skirmish scenario and rejects unknown ids"):
    assertEquals(ScenarioRegistry.find(Skirmish80x56.ScenarioId), Some(Skirmish80x56))
    assertEquals(ScenarioRegistry.Default, Skirmish80x56)
    assertEquals(ScenarioRegistry.find("non-existent-map"), None)
    assert(ScenarioRegistry.availableIds.contains(Skirmish80x56.ScenarioId))

  test("Skirmish80x56.buildInitialState is deterministic and symmetric across both players"):
    val state1: GameState = Skirmish80x56.buildInitialState(SampleSeed)
    val state2: GameState = Skirmish80x56.buildInitialState(SampleSeed)

    assertEquals(state1, state2)
    assertEquals(StateHash.compute(state1), StateHash.compute(state2))
    assertEquals(Skirmish80x56.rulesHash, StateHash.rulesHash(Skirmish80x56.rules))

    val p1Count: Int = state1.entities.valuesIterator.count(_.owner == Skirmish80x56.Player1)
    val p2Count: Int = state1.entities.valuesIterator.count(_.owner == Skirmish80x56.Player2)
    assert(p1Count > 0)
    assertEquals(p1Count, p2Count)
    assertEquals(
      state1.playerOf(Skirmish80x56.Player1).map(_.minerals),
      state1.playerOf(Skirmish80x56.Player2).map(_.minerals),
    )
    assertEquals(
      state1.playerOf(Skirmish80x56.Player1).map(_.supplyUsed),
      state1.playerOf(Skirmish80x56.Player2).map(_.supplyUsed),
    )
    assert(!state1.spatialGrid.isEmpty)
    assert(state1.fogOfWar.contains(Skirmish80x56.Player1.value))
    assert(state1.fogOfWar.contains(Skirmish80x56.Player2.value))
    assert(Skirmish80x56.rules.map.hasElevation)
    assertEquals(Skirmish80x56.rules.map.elevationAt(10, 28), 1)
    assertEquals(Skirmish80x56.rules.map.elevationAt(70, 28), 1)
    assertEquals(Skirmish80x56.rules.map.elevationAt(40, 28), 0)

  test("homeBaseFor returns player base anchor and falls back to map center for unknown player"):
    val p1Home: Vec2 = Skirmish80x56.homeBaseFor(Skirmish80x56.Player1)
    val p2Home: Vec2 = Skirmish80x56.homeBaseFor(Skirmish80x56.Player2)
    val fallback: Vec2 = Skirmish80x56.homeBaseFor(PlayerId(UnknownPlayerRaw))

    assertEquals(p1Home, Vec2.fromInts(10, 28))
    assertEquals(p2Home, Vec2.fromInts(70, 28))
    assertEquals(fallback, Vec2.fromInts(Skirmish80x56.ArenaWidth / 2, Skirmish80x56.ArenaHeight / 2))

  test("Skirmish80x56 workers start on the middle mineral patch and fan out from there"):
    val initial: GameState = Skirmish80x56.buildInitialState(SampleSeed)
    Vector((Skirmish80x56.Player1, Vec2.fromInts(3, 28)), (Skirmish80x56.Player2, Vec2.fromInts(77, 28))).foreach:
      (player, middlePatch) =>
        def targets(state: GameState): Vector[Vec2] =
          state.entities.iterator
            .collect:
              case (id, base) if base.owner == player && base.spec.isWorker =>
                state.entities(state.harvesters(id).resourceId.value).transform.position
            .toVector
        end targets

        assertEquals(targets(initial), Vector.fill(4)(middlePatch))
        val (later, _) = Simulation.runScript(initial, Skirmish80x56.rules, Map.empty, 40L)
        assert(targets(later).distinct.size > 1, s"Workers did not fan out: ${targets(later)}")

  test("both Skirmish80x56 players mine about the same amount, although their minerals are on opposite sides"):
    val initial: GameState = Skirmish80x56.buildInitialState(SampleSeed)
    val (_, events) = Simulation.runScript(initial, Skirmish80x56.rules, Map.empty, 2400L)
    def mined(player: PlayerId): Int =
      events
        .collect { case GameEvent.ResourcesDeposited(owner, _, amount) if owner == player => amount }
        .sum
    end mined
    val west: Int = mined(Skirmish80x56.Player1)
    val east: Int = mined(Skirmish80x56.Player2)
    assert(west > 0 && math.abs(west - east) * 20 <= west, s"Player 1 mined $west, player 2 mined $east")

  test("a refinery fits on every Skirmish80x56 geyser"):
    val initial: GameState = Skirmish80x56.buildInitialState(SampleSeed)
    val refinery: UnitSpec = Skirmish80x56.rules.specOf(UnitKinds.Refinery).get
    val geysers: Vector[Vec2] = initial.resources.iterator
      .collect { case (id, node) if node.kind == ResourceKind.Gas => initial.entities(id).transform.position }
      .toVector
    assertEquals(geysers.size, 8)
    geysers.foreach: at =>
      val anchor: TileCoord = TileCoord(at.x.floorInt - 1, at.y.floorInt - 1)
      assert(
        Placement.canPlace(initial, Skirmish80x56.rules.map, refinery, anchor),
        s"No room at (${at.x.toDouble}, ${at.y.toDouble})",
      )

end ScenarioRegistrySuite
