package bluesky.bench

import bluesky.core.model.{ GameState, ResourceKind }
import bluesky.core.sim.{ GameEvent, MovementPhase, Simulation, StandingUnits, StateHash }
import bluesky.engine.{ ParallelStepper, SequentialStepper }
import cats.effect.IO
import munit.CatsEffectSuite

final class StressScenarioSuite extends CatsEffectSuite:
  private inline val Zero = 0
  private inline val One = 1
  private inline val SmokeTicks = 5
  // Long enough for a worker to walk to the first building site and finish the building
  private inline val FullGameVerifyTicks = 600
  private inline val MinExpectedActiveGoals = StressScenario.LaneCount * 2

  private def runTicks(initial: GameState, ticks: Int): (GameState, Vector[GameEvent]) =
    val events = Vector.newBuilder[GameEvent]
    var state: GameState = initial
    var i: Int = Zero
    while i < ticks do
      val cmds = StressScenario.commandsForTick(state)
      val (next, emitted) = Simulation.step(state, cmds, StressScenario.rules)
      state = next
      events ++= emitted
      i += One
    (state, events.result())
  end runTicks

  test("StressScenario spawns 500 combat units, 48 workers, and full base infrastructure on 160x160 map"):
    val (initial, tick0Orders) = StressScenario.buildInitial()
    assertEquals(StressScenario.rules.map.width, StressScenario.ArenaWidth)
    assertEquals(StressScenario.rules.map.height, StressScenario.ArenaHeight)
    assert(initial.entityCount >= StressScenario.TotalCombatUnits + StressScenario.TotalWorkers)

    val (afterTick0, _) = Simulation.step(initial, tick0Orders, StressScenario.rules)
    assertEquals(afterTick0.harvesters.size, StressScenario.TotalWorkers)
    val goals = MovementPhase.collectGoals(afterTick0, StandingUnits.of(afterTick0), StressScenario.rules)
    assert(goals.valuesIterator.map(_.size).sum >= MinExpectedActiveGoals)

  test("StressScenario exercises mining, production, building construction, and combat cleanly"):
    val (initial, _) = StressScenario.buildInitial()
    val (_, events) = runTicks(initial, FullGameVerifyTicks)

    val mineralsDeposited: Int = events.count:
      case GameEvent.ResourcesDeposited(_, ResourceKind.Minerals, _) => true
      case _                                                         => false
    val gasDeposited: Int = events.count:
      case GameEvent.ResourcesDeposited(_, ResourceKind.Gas, _) => true
      case _                                                    => false
    val buildingsStarted: Int = events.count:
      case _: GameEvent.BuildingStarted => true
      case _                            => false
    val buildingsCompleted: Int = events.count:
      case _: GameEvent.BuildingCompleted => true
      case _                              => false
    val unitsSpawned: Int = events.count:
      case _: GameEvent.EntitySpawned => true
      case _                          => false
    val weaponsFired: Int = events.count:
      case _: GameEvent.WeaponFired => true
      case _                        => false
    val entitiesDestroyed: Int = events.count:
      case _: GameEvent.EntityDestroyed => true
      case _                            => false
    val rejectedOrBlocked: Int = events.count:
      case _: GameEvent.CommandRejected  => true
      case _: GameEvent.PlacementBlocked => true
      case _                             => false

    assert(mineralsDeposited > Zero, s"Expected mineral deposits, got $mineralsDeposited")
    assert(gasDeposited > Zero, s"Expected gas deposits, got $gasDeposited")
    assert(buildingsStarted > Zero, s"Expected buildings started, got $buildingsStarted")
    assert(buildingsCompleted > Zero, s"Expected buildings completed, got $buildingsCompleted")
    assert(unitsSpawned > Zero, s"Expected trained units spawned, got $unitsSpawned")
    assert(weaponsFired > Zero, s"Expected combat weapons fired, got $weaponsFired")
    assert(entitiesDestroyed > Zero, s"Expected combat casualties, got $entitiesDestroyed")
    assertEquals(rejectedOrBlocked, Zero)

  test("StressScenario produces bit-identical StateHash across SequentialStepper and ParallelStepper"):
    val (initial, _) = StressScenario.buildInitial()
    val seqStepper = SequentialStepper[IO]()
    val parStepper = ParallelStepper[IO]()

    def advance(stepper: bluesky.engine.SimulationStepper[IO], state: GameState, rem: Int): IO[GameState] =
      if rem <= Zero then IO.pure(state)
      else
        val cmds = StressScenario.commandsForTick(state)
        stepper.step(state, cmds, StressScenario.rules).flatMap((next, _) => advance(stepper, next, rem - One))
    end advance

    for
      seqEnd <- advance(seqStepper, initial, SmokeTicks)
      parEnd <- advance(parStepper, initial, SmokeTicks)
    yield assertEquals(StateHash.compute(seqEnd), StateHash.compute(parEnd))

end StressScenarioSuite
