package bluesky.bench

import bluesky.core.sim.{ MovementPhase, Simulation, StateHash }
import munit.FunSuite

final class StressScenarioSuite extends FunSuite:
  private inline val SmokeTicks = 2L
  private inline val ExpectedActiveGoals = StressScenario.LaneCount * 2

  test("StressScenario spawns 500 combat units on 160x160 map with 8 distinct active goals"):
    val (initial, tick0Orders) = StressScenario.buildInitial()
    assertEquals(StressScenario.rules.map.width, StressScenario.ArenaWidth)
    assertEquals(StressScenario.rules.map.height, StressScenario.ArenaHeight)
    assert(initial.entityCount >= StressScenario.TotalCombatUnits)

    val (afterTick0, _) = Simulation.step(initial, tick0Orders, StressScenario.rules)
    val goals = MovementPhase.collectGoals(afterTick0, StressScenario.rules)
    assertEquals(goals.size, ExpectedActiveGoals)

  test("StressScenario advances deterministically"):
    val (init1, orders1) = StressScenario.buildInitial()
    val (init2, orders2) = StressScenario.buildInitial()
    val script = Map(init1.tick -> orders1)
    val (end1, _) = Simulation.runScript(init1, StressScenario.rules, script, SmokeTicks)
    val (end2, _) = Simulation.runScript(init2, StressScenario.rules, Map(init2.tick -> orders2), SmokeTicks)
    assertEquals(StateHash.compute(end1), StateHash.compute(end2))

end StressScenarioSuite
