package bluesky.core.sim

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.*
import munit.ScalaCheckSuite
import org.scalacheck.Prop.*

final class SimulationSuite extends ScalaCheckSuite:

  private inline val DefaultSeed = 42L
  private inline val InitialMinerals = 50
  private inline val InitialGas = 0
  private inline val InitialSupplyCap = 10
  private inline val RiflemanHp = 45
  private inline val RiflemanSupply = 1
  private inline val TestTicks = 20L

  private val player1: PlayerId = PlayerId(1)
  private val player2: PlayerId = PlayerId(2)
  private val riflemanKind: UnitKindId = UnitKindId(1)

  private val rules: GameRules = GameRules.fromSpecs(
    Seq(
      UnitSpec(
        kind = riflemanKind,
        name = "Rifleman",
        maxHp = Fixed.fromInt(RiflemanHp),
        moveSpeed = Fixed.fromRatio(3L, 1L),
        radius = Fixed.fromRatio(3L, 8L),
        supplyCost = RiflemanSupply,
        layer = MovementLayer.Ground,
      ),
    ),
  )

  private def newMatch(seed: Long = DefaultSeed): GameState =
    GameState.initial(
      seed = seed,
      players = Vector(
        PlayerState(player1, InitialMinerals, InitialGas, 0, InitialSupplyCap, 0),
        PlayerState(player2, InitialMinerals, InitialGas, 0, InitialSupplyCap, 0),
      ),
    )
  end newMatch

  test("spawning a unit updates ECS tables, supply, and emits EntitySpawned"):
    val spawnPos: Vec2 = Vec2.fromInts(10, 12)
    val cmd: PlayerCommand = PlayerCommand(Tick.Zero, player1, CommandPayload.SpawnUnit(riflemanKind, spawnPos))
    val (next, events) = Simulation.step(newMatch(), Vector(cmd), rules)

    assertEquals(next.tick, Tick(1L))
    assertEquals(next.entityCount, 1)
    assertEquals(next.entityOf(EntityId.First).map(_.transform.position), Some(spawnPos))
    assertEquals(next.vitals.get(EntityId.First.value).map(_.hp), Some(Fixed.fromInt(RiflemanHp)))
    assertEquals(next.playerOf(player1).map(_.supplyUsed), Some(RiflemanSupply))
    assertEquals(events, Vector(GameEvent.EntitySpawned(EntityId.First, riflemanKind, player1, spawnPos)))

  test("issuing orders supports replace and shift-queuing, and rejects enemy-owned entities"):
    val spawnCmd: PlayerCommand = PlayerCommand(Tick.Zero, player1, CommandPayload.SpawnUnit(riflemanKind, Vec2.Zero))
    val (s1, _) = Simulation.step(newMatch(), Vector(spawnCmd), rules)

    val order1: UnitOrder = UnitOrder.MoveTo(Vec2.fromInts(5, 5))
    val order2: UnitOrder = UnitOrder.MoveTo(Vec2.fromInts(9, 9))

    val issue1: PlayerCommand =
      PlayerCommand(s1.tick, player1, CommandPayload.IssueOrder(Vector(EntityId.First), order1, queued = false))
    val enemyAttempt: PlayerCommand =
      PlayerCommand(s1.tick, player2, CommandPayload.IssueOrder(Vector(EntityId.First), order2, queued = false))

    val (s2, events2) = Simulation.step(s1, Vector(enemyAttempt, issue1), rules)
    assertEquals(s2.orders.get(EntityId.First.value), Some(OrderQueue(Vector(order1))))
    assert(events2.contains(GameEvent.OrderIssued(EntityId.First, order1, queued = false)))
    assert(events2.exists:
      case GameEvent.CommandRejected(p, _) => p == player2
      case _                               => false
    )

    val queue2: PlayerCommand =
      PlayerCommand(s2.tick, player1, CommandPayload.IssueOrder(Vector(EntityId.First), order2, queued = true))
    val (s3, _) = Simulation.step(s2, Vector(queue2), rules)
    assertEquals(s3.orders.get(EntityId.First.value), Some(OrderQueue(Vector(order1, order2))))

  test("lethal damage removes entity from all ECS tables, refunds supply, and emits EntityDestroyed"):
    val spawnPos: Vec2 = Vec2.fromInts(4, 6)
    val spawnCmd: PlayerCommand = PlayerCommand(Tick.Zero, player1, CommandPayload.SpawnUnit(riflemanKind, spawnPos))
    val (s1, _) = Simulation.step(newMatch(), Vector(spawnCmd), rules)

    val killCmd: PlayerCommand =
      PlayerCommand(s1.tick, player2, CommandPayload.DebugDealDamage(EntityId.First, Fixed.fromInt(RiflemanHp)))
    val (s2, events) = Simulation.step(s1, Vector(killCmd), rules)

    assertEquals(s2.entityCount, 0)
    assert(s2.vitals.isEmpty)
    assert(s2.velocities.isEmpty)
    assert(s2.orders.isEmpty)
    assertEquals(s2.playerOf(player1).map(_.supplyUsed), Some(0))
    assertEquals(
      events,
      Vector(
        GameEvent.EntityDamaged(EntityId.First, riflemanKind, player1, player2, spawnPos),
        GameEvent.EntityDestroyed(EntityId.First, riflemanKind, player1, spawnPos),
      ),
    )

  property("identical initial state and command script always produce bit-identical state and events"):
    forAll: (seed: Long) =>
      val script: Map[Tick, Vector[PlayerCommand]] = Map(
        Tick(0L) -> Vector(
          PlayerCommand(Tick(0L), player2, CommandPayload.SpawnUnit(riflemanKind, Vec2.fromInts(20, 20))),
          PlayerCommand(Tick(0L), player1, CommandPayload.SpawnUnit(riflemanKind, Vec2.fromInts(2, 2))),
        ),
        Tick(3L) -> Vector(
          PlayerCommand(
            Tick(3L),
            player1,
            CommandPayload.IssueOrder(Vector(EntityId.First), UnitOrder.MoveTo(Vec2.fromInts(10, 10)), queued = false),
          ),
        ),
        Tick(10L) -> Vector(
          PlayerCommand(Tick(10L), player1, CommandPayload.DebugDealDamage(EntityId.First.next, Fixed.fromInt(100))),
        ),
      )

      val (stateA, eventsA) = Simulation.runScript(newMatch(seed), rules, script, TestTicks)
      val (stateB, eventsB) = Simulation.runScript(newMatch(seed), rules, script, TestTicks)
      assertEquals(stateA, stateB)
      assertEquals(eventsA, eventsB)

end SimulationSuite
