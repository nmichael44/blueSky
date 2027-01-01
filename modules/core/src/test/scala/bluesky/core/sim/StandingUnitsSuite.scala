package bluesky.core.sim

import bluesky.core.math.Vec2
import bluesky.core.model.*
import bluesky.core.scenario.StandardUnits
import bluesky.core.world.{ StaticMap, Tile }
import munit.FunSuite
import scala.collection.immutable.BitSet

final class StandingUnitsSuite extends FunSuite:
  private val player: PlayerId = PlayerId(1)
  private val rules: GameRules =
    GameRules.fromSpecs(StandardUnits.Specs, StaticMap.fromBuilder(40, 40)((_, _) => Tile.Open))

  test("units without an order or on hold position are parked, those that harvest or have somewhere to go are not"):
    val initial: GameState = GameState.initial(7L, Vector(PlayerState(player, 50, 0, 0, 100, 0)))
    val kinds: Vector[UnitKindId] =
      Vector(UnitKinds.Marine, UnitKinds.Marine, UnitKinds.Marine, UnitKinds.Scout, UnitKinds.Worker)
    val spawns: Vector[CommandPayload] =
      kinds.zipWithIndex.map((kind, i) => CommandPayload.SpawnUnit(kind, Vec2.fromInts(5 + 3 * i, 5))) ++
        Vector(
          CommandPayload.SpawnUnit(UnitKinds.CommandBase, Vec2.fromInts(20, 20)),
          CommandPayload.SpawnResourceNode(ResourceKind.Minerals, Vec2.fromInts(30, 30), 500),
        )
    val (spawned, _) = Simulation.step(initial, spawns.map(PlayerCommand(initial.tick, player, _)), rules)
    val ids: Vector[EntityId] = spawned.entities.keysIterator.map(EntityId(_)).toVector
    val Vector(idle, moving, holding, scout, worker) = ids.take(kinds.size): @unchecked
    val mineral: EntityId = EntityId(spawned.resources.keysIterator.next())
    val orders: Vector[PlayerCommand] =
      Vector(
        moving -> UnitOrder.MoveTo(Vec2.fromInts(30, 5)),
        holding -> UnitOrder.HoldPosition,
        scout -> UnitOrder.HoldPosition,
        worker -> UnitOrder.Gather(mineral),
      ).map: (id, order) =>
        PlayerCommand(spawned.tick, player, CommandPayload.IssueOrder(Vector(id), order, queued = false))
    val (state, _) = Simulation.step(spawned, orders, rules)

    val standing: StandingUnits = StandingUnits.of(state)
    assertEquals(standing.parked, BitSet(idle.value, holding.value, scout.value))
    // Aircraft are in nobody's way.
    assertEquals(standing.holding, BitSet(holding.value))
    assert(standing.anyParked && standing.anyHolding)

    // Others can still pass through a worker that is to hold its position after harvesting.
    val holdLater: OrderQueue = OrderQueue(Vector(UnitOrder.HoldPosition))
    val harvesting: GameState = state.copy(orders = state.orders.updated(worker.value, holdLater))
    assert(harvesting.harvesters.contains(worker.value))
    assertEquals(StandingUnits.of(harvesting), standing)

end StandingUnitsSuite
