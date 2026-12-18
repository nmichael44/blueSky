package bluesky.core.sim

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.*
import bluesky.core.world.StaticMap
import munit.FunSuite

final class EconomySuite extends FunSuite:

  private inline val Seed = 101L
  private inline val MapSize = 24
  private inline val WorkerCost = 50
  private inline val MarineCost = 50
  private inline val DepotCost = 100
  private inline val BarracksCost = 150
  private inline val FactoryCost = 150
  private inline val FactoryGasCost = 100
  private inline val BuildTicks = 10
  private inline val TrainTicks = 8
  private inline val BaseSupply = 10
  private inline val DepotSupply = 8
  private inline val MineralPatchAmount = 100
  private inline val HarvestLoopTicks = 120L

  private val player1: PlayerId = PlayerId(1)
  private val workerKind: UnitKindId = UnitKindId(1)
  private val marineKind: UnitKindId = UnitKindId(2)
  private val baseKind: UnitKindId = UnitKindId(10)
  private val depotKind: UnitKindId = UnitKindId(11)
  private val barracksKind: UnitKindId = UnitKindId(12)
  private val factoryKind: UnitKindId = UnitKindId(13)

  private val rules: GameRules = GameRules.fromSpecs(
    specs = Seq(
      UnitSpec(
        kind = workerKind,
        name = "Worker",
        maxHp = Fixed.fromInt(45),
        moveSpeed = Fixed.fromInt(4),
        radius = Fixed.fromRatio(1L, 3L),
        supplyCost = 1,
        layer = MovementLayer.Ground,
        mineralCost = WorkerCost,
        buildTicks = TrainTicks,
        isWorker = true,
      ),
      UnitSpec(
        kind = marineKind,
        name = "Marine",
        maxHp = Fixed.fromInt(45),
        moveSpeed = Fixed.fromInt(4),
        radius = Fixed.fromRatio(3L, 8L),
        supplyCost = 1,
        layer = MovementLayer.Ground,
        mineralCost = MarineCost,
        buildTicks = TrainTicks,
      ),
      UnitSpec(
        kind = baseKind,
        name = "Command Base",
        maxHp = Fixed.fromInt(1500),
        moveSpeed = Fixed.Zero,
        radius = Fixed.fromInt(2),
        supplyCost = 0,
        layer = MovementLayer.Ground,
        supplyProvided = BaseSupply,
        footprintTiles = 4,
        isDropoff = true,
        trainableKinds = Vector(workerKind),
      ),
      UnitSpec(
        kind = depotKind,
        name = "Supply Depot",
        maxHp = Fixed.fromInt(400),
        moveSpeed = Fixed.Zero,
        radius = Fixed.One,
        supplyCost = 0,
        layer = MovementLayer.Ground,
        mineralCost = DepotCost,
        buildTicks = BuildTicks,
        supplyProvided = DepotSupply,
        footprintTiles = 2,
      ),
      UnitSpec(
        kind = barracksKind,
        name = "Barracks",
        maxHp = Fixed.fromInt(1000),
        moveSpeed = Fixed.Zero,
        radius = Fixed.fromRatio(3L, 2L),
        supplyCost = 0,
        layer = MovementLayer.Ground,
        mineralCost = BarracksCost,
        buildTicks = BuildTicks,
        footprintTiles = 3,
        trainableKinds = Vector(marineKind),
      ),
      UnitSpec(
        kind = factoryKind,
        name = "Factory",
        maxHp = Fixed.fromInt(1250),
        moveSpeed = Fixed.Zero,
        radius = Fixed.fromRatio(3L, 2L),
        supplyCost = 0,
        layer = MovementLayer.Ground,
        mineralCost = FactoryCost,
        gasCost = FactoryGasCost,
        buildTicks = BuildTicks,
        footprintTiles = 3,
        prerequisites = Vector(barracksKind),
      ),
    ),
    map = StaticMap.open(MapSize, MapSize),
  )

  private def initialMatch(minerals: Int, gas: Int = 0, supplyCap: Int = 0): GameState =
    GameState.initial(Seed, Vector(PlayerState(player1, minerals, gas, 0, supplyCap)))
  end initialMatch

  test("worker harvests minerals, delivers to Command Base, and loops automatically"):
    // Neutral (playerId 0) sorts before player1 (playerId 1) in CommandPhase
    val mineralId: EntityId = EntityId(1)
    val baseId: EntityId = EntityId(2)
    val workerId: EntityId = EntityId(3)

    val script: Map[Tick, Vector[PlayerCommand]] = Map(
      Tick(0L) -> Vector(
        PlayerCommand(
          Tick(0L),
          PlayerId.Neutral,
          CommandPayload.SpawnResourceNode(ResourceKind.Minerals, Vec2.fromInts(4, 10), MineralPatchAmount),
        ),
        PlayerCommand(Tick(0L), player1, CommandPayload.SpawnUnit(baseKind, Vec2.fromInts(10, 10))),
        PlayerCommand(Tick(0L), player1, CommandPayload.SpawnUnit(workerKind, Vec2.fromInts(7, 10))),
      ),
      Tick(1L) -> Vector(
        PlayerCommand(
          Tick(1L),
          player1,
          CommandPayload.IssueOrder(Vector(workerId), UnitOrder.Gather(mineralId), queued = false),
        ),
      ),
    )

    val (finalState, events) = Simulation.runScript(initialMatch(minerals = 0), rules, script, HarvestLoopTicks)
    val depositedMinerals: Int = finalState.playerOf(player1).map(_.minerals).getOrElse(0)
    assert(depositedMinerals >= 10, s"Expected at least 2 harvest trips (>=10 minerals), got $depositedMinerals")
    assert(events.exists:
      case GameEvent.ResourcesDeposited(p, ResourceKind.Minerals, amt) => p == player1 && amt == 5
      case _                                                           => false
    )
    assert(finalState.resources(mineralId.value).remaining < MineralPatchAmount)
    assert(finalState.entityOf(baseId).isDefined)

  test("building placement blocks tiles, constructs over buildTicks, and grants supply on completion"):
    val workerId: EntityId = EntityId(1)
    val depotId: EntityId = EntityId(2)
    val anchor: TileCoord = TileCoord(12, 12)

    val script: Map[Tick, Vector[PlayerCommand]] = Map(
      Tick(0L) -> Vector(PlayerCommand(Tick(0L), player1, CommandPayload.SpawnUnit(workerKind, Vec2.fromInts(10, 12)))),
      Tick(1L) -> Vector(PlayerCommand(Tick(1L), player1, CommandPayload.PlaceBuilding(workerId, depotKind, anchor))),
    )

    // Mid-construction check (tick 3)
    val (midState, midEvents) = Simulation.runScript(initialMatch(minerals = 200), rules, script, 3L)
    assert(midState.underConstruction.contains(depotId.value))
    assertEquals(midState.playerOf(player1).map(_.minerals), Some(200 - DepotCost))
    assertEquals(midState.playerOf(player1).map(_.supplyCap), Some(0))
    assert(midState.dynamicBlocked.contains(rules.map.indexOf(anchor.x, anchor.y)))
    assert(midState.obstacleVersion > 0)
    assert(midEvents.contains(GameEvent.BuildingStarted(depotId, depotKind, player1, anchor)))

    // Post-completion check
    val (doneState, doneEvents) =
      Simulation.runScript(initialMatch(minerals = 200), rules, script, BuildTicks.toLong + 3L)
    assert(!doneState.underConstruction.contains(depotId.value))
    assertEquals(doneState.playerOf(player1).map(_.supplyCap), Some(DepotSupply))
    assert(doneEvents.contains(GameEvent.BuildingCompleted(depotId, depotKind, player1)))

  test("tech tree rejects Factory without completed Barracks and allows it once Barracks completes"):
    val workerId: EntityId = EntityId(1)
    val barracksAnchor: TileCoord = TileCoord(4, 4)
    val factoryAnchor: TileCoord = TileCoord(10, 4)

    val script: Map[Tick, Vector[PlayerCommand]] = Map(
      Tick(0L) -> Vector(PlayerCommand(Tick(0L), player1, CommandPayload.SpawnUnit(workerKind, Vec2.fromInts(2, 2)))),
      // Try building Factory before Barracks exists -> rejected
      Tick(1L) -> Vector(
        PlayerCommand(Tick(1L), player1, CommandPayload.PlaceBuilding(workerId, factoryKind, factoryAnchor)),
      ),
      // Build Barracks
      Tick(2L) -> Vector(
        PlayerCommand(Tick(2L), player1, CommandPayload.PlaceBuilding(workerId, barracksKind, barracksAnchor)),
      ),
      // Try building Factory while Barracks is still under construction -> rejected
      Tick(4L) -> Vector(
        PlayerCommand(Tick(4L), player1, CommandPayload.PlaceBuilding(workerId, factoryKind, factoryAnchor)),
      ),
      // Try again after Barracks completes -> accepted!
      Tick(BuildTicks.toLong + 4L) -> Vector(
        PlayerCommand(
          Tick(BuildTicks.toLong + 4L),
          player1,
          CommandPayload.PlaceBuilding(workerId, factoryKind, factoryAnchor),
        ),
      ),
    )

    val (finalState, events) =
      Simulation.runScript(initialMatch(minerals = 500, gas = 200), rules, script, BuildTicks.toLong * 2L + 8L)
    val prereqFailures: Int = events.count:
      case GameEvent.TechPrerequisiteMissing(p, req) => p == player1 && req == barracksKind
      case _                                         => false
    assertEquals(prereqFailures, 2)
    assert(finalState.hasCompletedBuilding(player1, barracksKind))
    assert(finalState.hasCompletedBuilding(player1, factoryKind))

  test("production queue trains a unit after buildTicks and respects supply cap"):
    val barracksId: EntityId = EntityId(1)
    val script: Map[Tick, Vector[PlayerCommand]] = Map(
      Tick(0L) -> Vector(PlayerCommand(Tick(0L), player1, CommandPayload.SpawnUnit(barracksKind, Vec2.fromInts(8, 8)))),
      Tick(1L) -> Vector(PlayerCommand(Tick(1L), player1, CommandPayload.TrainUnit(barracksId, marineKind))),
    )

    // With supplyCap = 0 -> training stalls with SupplyBlocked
    val (blockedState, blockedEvents) =
      Simulation.runScript(initialMatch(minerals = 100, supplyCap = 0), rules, script, TrainTicks.toLong + 3L)
    assertEquals(blockedState.entityCount, 1)
    assert(blockedEvents.contains(GameEvent.SupplyBlocked(player1)))

    // With supplyCap = 5 -> Marine spawns cleanly!
    val (okState, _) =
      Simulation.runScript(initialMatch(minerals = 100, supplyCap = 5), rules, script, TrainTicks.toLong + 3L)
    assertEquals(okState.entityCount, 2)
    assertEquals(okState.playerOf(player1).map(_.minerals), Some(100 - MarineCost))
    assertEquals(okState.playerOf(player1).map(_.supplyUsed), Some(1))

  test("newly trained units immediately march to a building's rally point and follow chained waypoints"):
    val barracksId: EntityId = EntityId(1)
    val marineId: EntityId = EntityId(2)
    val rally1: Vec2 = Vec2.fromInts(14, 8)
    val rally2: Vec2 = Vec2.fromInts(14, 15)

    val script: Map[Tick, Vector[PlayerCommand]] = Map(
      Tick(0L) -> Vector(PlayerCommand(Tick(0L), player1, CommandPayload.SpawnUnit(barracksKind, Vec2.fromInts(6, 8)))),
      Tick(1L) -> Vector(
        PlayerCommand(
          Tick(1L),
          player1,
          CommandPayload.IssueOrder(Vector(barracksId), UnitOrder.MoveTo(rally1), queued = false),
        ),
        PlayerCommand(Tick(1L), player1, CommandPayload.TrainUnit(barracksId, marineKind)),
      ),
      Tick(2L) -> Vector(
        PlayerCommand(
          Tick(2L),
          player1,
          CommandPayload.IssueOrder(Vector(barracksId), UnitOrder.MoveTo(rally2), queued = true),
        ),
      ),
    )

    // Right after training finishes, rally point is stored on producer and marine starts moving
    val (spawnState, _) =
      Simulation.runScript(initialMatch(minerals = 100, supplyCap = 5), rules, script, TrainTicks.toLong + 2L)
    assertEquals(spawnState.producers(barracksId.value).rallyPoint, Some(rally1))
    assertEquals(spawnState.producers(barracksId.value).rallyOrders.size, 2)
    assert(spawnState.orders(barracksId.value).isEmpty)

    // Give enough ticks for the marine to walk through rally1 and arrive at rally2
    val (finalState, _) = Simulation.runScript(initialMatch(minerals = 100, supplyCap = 5), rules, script, 140L)
    val marinePos: Vec2 = finalState.entityOf(marineId).get.transform.position
    assert(
      marinePos.distanceSquaredTo(rally2) <= Fixed.One.squared,
      s"Expected marine to reach final rally point $rally2, got (${marinePos.x.toDouble}, ${marinePos.y.toDouble})",
    )

  test("Command Base rallied to a mineral patch sends newly trained workers to harvest automatically"):
    val mineralId: EntityId = EntityId(1)
    val baseId: EntityId = EntityId(2)

    val script: Map[Tick, Vector[PlayerCommand]] = Map(
      Tick(0L) -> Vector(
        PlayerCommand(
          Tick(0L),
          PlayerId.Neutral,
          CommandPayload.SpawnResourceNode(ResourceKind.Minerals, Vec2.fromInts(4, 10), MineralPatchAmount),
        ),
        PlayerCommand(Tick(0L), player1, CommandPayload.SpawnUnit(baseKind, Vec2.fromInts(10, 10))),
      ),
      Tick(1L) -> Vector(
        PlayerCommand(
          Tick(1L),
          player1,
          CommandPayload.IssueOrder(Vector(baseId), UnitOrder.Gather(mineralId), queued = false),
        ),
        PlayerCommand(Tick(1L), player1, CommandPayload.TrainUnit(baseId, workerKind)),
      ),
    )

    val (finalState, _) = Simulation.runScript(
      initialMatch(minerals = WorkerCost, supplyCap = 0),
      rules,
      script,
      HarvestLoopTicks + TrainTicks.toLong,
    )
    val deposited: Int = finalState.playerOf(player1).map(_.minerals).getOrElse(0)
    assert(deposited >= 5, s"Expected rallied worker to harvest and deposit minerals, got $deposited")

  test("StopUnits clears a building's rally point"):
    val barracksId: EntityId = EntityId(1)
    val script: Map[Tick, Vector[PlayerCommand]] = Map(
      Tick(0L) -> Vector(PlayerCommand(Tick(0L), player1, CommandPayload.SpawnUnit(barracksKind, Vec2.fromInts(8, 8)))),
      Tick(1L) -> Vector(
        PlayerCommand(
          Tick(1L),
          player1,
          CommandPayload.IssueOrder(Vector(barracksId), UnitOrder.MoveTo(Vec2.fromInts(16, 8)), queued = false),
        ),
      ),
      Tick(2L) -> Vector(PlayerCommand(Tick(2L), player1, CommandPayload.StopUnits(Vector(barracksId)))),
    )

    val (finalState, _) = Simulation.runScript(initialMatch(minerals = 100, supplyCap = 5), rules, script, 4L)
    assertEquals(finalState.producers(barracksId.value).rallyPoint, None)
    assert(finalState.producers(barracksId.value).rallyOrders.isEmpty)

  test("marines spawned from a 3x3 Barracks reach diagonal rally points in all four quadrants"):
    val barracksId: EntityId = EntityId(1)
    val marineId: EntityId = EntityId(2)
    val diagonals: Vector[Vec2] = Vector(
      Vec2.fromInts(16, 18), // south-east (exact diagonal from bug report)
      Vec2.fromInts(3, 18),  // south-west
      Vec2.fromInts(16, 3),  // north-east
      Vec2.fromInts(3, 3),   // north-west
    )
    diagonals.foreach: rallyTarget =>
      val script: Map[Tick, Vector[PlayerCommand]] = Map(
        Tick(0L) -> Vector(
          PlayerCommand(Tick(0L), player1, CommandPayload.SpawnUnit(barracksKind, Vec2.fromInts(10, 10))),
        ),
        Tick(1L) -> Vector(
          PlayerCommand(
            Tick(1L),
            player1,
            CommandPayload.IssueOrder(Vector(barracksId), UnitOrder.MoveTo(rallyTarget), queued = false),
          ),
          PlayerCommand(Tick(1L), player1, CommandPayload.TrainUnit(barracksId, marineKind)),
        ),
      )
      val (finalState, _) = Simulation.runScript(initialMatch(minerals = 100, supplyCap = 5), rules, script, 120L)
      val pos: Vec2 = finalState.entityOf(marineId).get.transform.position
      assert(
        pos.distanceSquaredTo(rallyTarget) <= Fixed.One.squared,
        s"Marine stuck before reaching diagonal rally $rallyTarget; stopped at (${pos.x.toDouble}, ${pos.y.toDouble})",
      )

end EconomySuite
