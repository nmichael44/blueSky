package bluesky.core.sim

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.*
import bluesky.core.world.{ StaticMap, Tile }
import munit.FunSuite
import scala.collection.immutable.IntMap

final class StateHashSuite extends FunSuite:
  private inline val Seed = 4242L
  private inline val OtherSeed = 9999L
  private inline val SimTicks = 40L
  private inline val InitialMinerals = 100
  private inline val InitialGas = 50
  private inline val SupplyCap = 20
  private inline val ZeroSupply = 0
  private inline val MarineHp = 45
  private inline val MarineDamage = 6
  private inline val MarineRange = 5
  private inline val MarineCooldown = 12
  private inline val MapSize = 16
  private inline val WallX = 5
  private inline val WallY = 5

  private val player1: PlayerId = PlayerId(1)
  private val player2: PlayerId = PlayerId(2)
  private val marineKind: UnitKindId = UnitKindId(1)

  private val marineSpec: UnitSpec = UnitSpec(
    kind = marineKind,
    name = "Marine",
    maxHp = Fixed.fromInt(MarineHp),
    moveSpeed = Fixed.fromRatio(3, 10),
    radius = Fixed.Half,
    supplyCost = 1,
    layer = MovementLayer.Ground,
    weapon = Some(WeaponSpec(Fixed.fromInt(MarineDamage), Fixed.fromInt(MarineRange), MarineCooldown)),
  )

  private val baseRules: GameRules =
    GameRules.fromSpecs(Seq(marineSpec), StaticMap.open(MapSize, MapSize))

  private def initialPair(seed: Long): GameState =
    GameState.initial(
      seed = seed,
      players = Vector(
        PlayerState(player1, InitialMinerals, InitialGas, ZeroSupply, SupplyCap, 0),
        PlayerState(player2, InitialMinerals, InitialGas, ZeroSupply, SupplyCap, 0),
      ),
    )
  end initialPair

  test("identical simulations produce bit-identical StateHash values"):
    val commands: Map[Tick, Vector[PlayerCommand]] = Map(
      Tick.Zero -> Vector(
        PlayerCommand(Tick.Zero, player1, CommandPayload.SpawnUnit(marineKind, Vec2.fromInts(2, 2))),
        PlayerCommand(Tick.Zero, player2, CommandPayload.SpawnUnit(marineKind, Vec2.fromInts(6, 2))),
      ),
      Tick(1L) -> Vector(
        PlayerCommand(
          Tick(1L),
          player1,
          CommandPayload.IssueOrder(Vector(EntityId(1)), UnitOrder.AttackMove(Vec2.fromInts(6, 2)), queued = false),
        ),
      ),
    )

    val (stateA, _) = Simulation.runScript(initialPair(Seed), baseRules, commands, SimTicks)
    val (stateB, _) = Simulation.runScript(initialPair(Seed), baseRules, commands, SimTicks)

    assertEquals(StateHash.compute(stateA), StateHash.compute(stateB))

  test("StateHash detects differences in seed, resources, entity position, vitals, and match outcome"):
    val base: GameState = initialPair(Seed)
    val baseHash: Long = StateHash.compute(base)

    val diffSeed: GameState = initialPair(OtherSeed)
    assertNotEquals(StateHash.compute(diffSeed), baseHash)

    val diffMinerals: GameState = base.copy(
      players = base.players.updated(
        player1.value,
        base.players(player1.value).copy(minerals = InitialMinerals + 1),
      ),
    )
    assertNotEquals(StateHash.compute(diffMinerals), baseHash)

    val diffBuildings: GameState = base.copy(
      players = base.players.updated(
        player1.value,
        base.players(player1.value).addBuildingCount(1),
      ),
    )
    assertNotEquals(StateHash.compute(diffBuildings), baseHash)

    val withWinner: GameState = base.copy(outcome = MatchOutcome.Won(player1))
    val withOtherWinner: GameState = base.copy(outcome = MatchOutcome.Won(player2))
    val withDraw: GameState = base.copy(outcome = MatchOutcome.Draw)
    val outcomeHashes: Set[Long] =
      Set(base, withWinner, withOtherWinner, withDraw).map(StateHash.compute)
    assertEquals(outcomeHashes.size, 4)

    val spawnCmd: Map[Tick, Vector[PlayerCommand]] = Map(
      Tick.Zero -> Vector(PlayerCommand(Tick.Zero, player1, CommandPayload.SpawnUnit(marineKind, Vec2.fromInts(3, 3)))),
    )
    val (spawned, _) = Simulation.runScript(base, baseRules, spawnCmd, 1L)
    val spawnedHash: Long = StateHash.compute(spawned)
    assertNotEquals(spawnedHash, baseHash)

    val nudgedEntity: EntityBase = spawned.entities(1).copy(
      transform = spawned.entities(1).transform.copy(
        position = Vec2(
          spawned.entities(1).transform.position.x + Fixed.Epsilon,
          spawned.entities(1).transform.position.y,
        ),
      ),
    )
    val nudged: GameState = spawned.copy(entities = spawned.entities.updated(1, nudgedEntity))
    assertNotEquals(StateHash.compute(nudged), spawnedHash)

    val damaged: GameState = spawned.copy(
      vitals = spawned.vitals.updated(1, spawned.vitals(1).applyDamage(Fixed.One)),
    )
    assertNotEquals(StateHash.compute(damaged), spawnedHash)

    val holdState: GameState = spawned.copy(
      orders = spawned.orders.updated(1, OrderQueue(Vector(UnitOrder.HoldPosition))),
    )
    val patrolNoOrigin: GameState = spawned.copy(
      orders = spawned.orders.updated(1, OrderQueue(Vector(UnitOrder.Patrol(Vec2.fromInts(8, 8))))),
    )
    val patrolWithOrigin: GameState = spawned.copy(
      orders = spawned.orders.updated(
        1,
        OrderQueue(Vector(UnitOrder.Patrol(Vec2.fromInts(8, 8), Some(Vec2.fromInts(3, 3))))),
      ),
    )
    assertNotEquals(StateHash.compute(holdState), spawnedHash)
    assertNotEquals(StateHash.compute(patrolNoOrigin), StateHash.compute(holdState))
    assertNotEquals(StateHash.compute(patrolWithOrigin), StateHash.compute(patrolNoOrigin))

    val blocked: GameState =
      holdState.copy(orders = holdState.orders.transform((_, queue) => queue.copy(blockedTicks = 1)))
    assertNotEquals(StateHash.compute(blocked), StateHash.compute(holdState))

  test("StateHash and rulesHash cover refineries"):
    val geyser: ResourceNode = ResourceNode(ResourceKind.Gas, 100, refineryId = None)
    def hashWith(node: ResourceNode): Long =
      StateHash.compute(initialPair(Seed).copy(resources = IntMap(1 -> node)))
    end hashWith
    assertNotEquals(hashWith(geyser.copy(refineryId = Some(EntityId(2)))), hashWith(geyser))

    val asRefinery: GameRules =
      GameRules.fromSpecs(Seq(marineSpec.copy(isRefinery = true)), StaticMap.open(MapSize, MapSize))
    assertNotEquals(StateHash.rulesHash(asRefinery), StateHash.rulesHash(baseRules))

  test("StateHash is independent of IntMap construction order"):
    val p1: PlayerState = PlayerState(player1, InitialMinerals, InitialGas, ZeroSupply, SupplyCap, 0)
    val p2: PlayerState = PlayerState(player2, InitialMinerals, InitialGas, ZeroSupply, SupplyCap, 0)
    val forward: GameState = GameState.initial(Seed, Vector(p1, p2))
    val reversed: GameState = GameState.initial(Seed, Vector(p2, p1))
    assertEquals(StateHash.compute(forward), StateHash.compute(reversed))

  test("rulesHash is deterministic and sensitive to unit spec and terrain changes"):
    val hashA: Long = StateHash.rulesHash(baseRules)
    val hashB: Long = StateHash.rulesHash(GameRules.fromSpecs(Seq(marineSpec), StaticMap.open(MapSize, MapSize)))
    assertEquals(hashA, hashB)

    val buffedSpec: UnitSpec = marineSpec.copy(maxHp = Fixed.fromInt(MarineHp + 1))
    val buffedRules: GameRules = GameRules.fromSpecs(Seq(buffedSpec), StaticMap.open(MapSize, MapSize))
    assertNotEquals(StateHash.rulesHash(buffedRules), hashA)

    val walledMap: StaticMap = StaticMap.fromBuilder(MapSize, MapSize): (x, y) =>
      if x == WallX && y == WallY then Tile.Wall else Tile.Open
    val walledRules: GameRules = GameRules(IntMap(marineKind.value -> marineSpec), walledMap)
    assertNotEquals(StateHash.rulesHash(walledRules), hashA)

end StateHashSuite
