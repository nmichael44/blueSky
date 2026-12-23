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
  private val player2: PlayerId = PlayerId(2)
  private val workerKind: UnitKindId = UnitKindId(1)
  private val marineKind: UnitKindId = UnitKindId(2)
  private val baseKind: UnitKindId = UnitKindId(10)
  private val depotKind: UnitKindId = UnitKindId(11)
  private val barracksKind: UnitKindId = UnitKindId(12)
  private val factoryKind: UnitKindId = UnitKindId(13)
  private val expansionKind: UnitKindId = UnitKindId(14)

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
      UnitSpec(
        kind = expansionKind,
        name = "Expansion Base",
        maxHp = Fixed.fromInt(1500),
        moveSpeed = Fixed.Zero,
        radius = Fixed.One,
        supplyCost = 0,
        layer = MovementLayer.Ground,
        mineralCost = DepotCost,
        buildTicks = BuildTicks,
        supplyProvided = BaseSupply,
        footprintTiles = 2,
        isDropoff = true,
      ),
    ),
    map = StaticMap.open(MapSize, MapSize),
  )

  private def initialMatch(minerals: Int, gas: Int = 0, supplyCap: Int = 0): GameState =
    GameState.initial(Seed, Vector(PlayerState(player1, minerals, gas, 0, supplyCap, 0)))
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

  test("dropoffs index tracks spawn, construction completion, and destruction per player"):
    val workerId: EntityId = EntityId(1)
    val initialBaseId: EntityId = EntityId(2)
    val expansionId: EntityId = EntityId(3)
    val expansionAnchor: TileCoord = TileCoord(16, 16)

    val script: Map[Tick, Vector[PlayerCommand]] = Map(
      Tick(0L) -> Vector(
        PlayerCommand(Tick(0L), player1, CommandPayload.SpawnUnit(workerKind, Vec2.fromInts(14, 16))),
        PlayerCommand(Tick(0L), player1, CommandPayload.SpawnUnit(baseKind, Vec2.fromInts(6, 6))),
      ),
      Tick(1L) -> Vector(
        PlayerCommand(Tick(1L), player1, CommandPayload.PlaceBuilding(workerId, expansionKind, expansionAnchor)),
      ),
    )

    // Mid-construction: only initialBaseId is indexed, expansionId is not yet a completed dropoff
    val (midState, _) = Simulation.runScript(initialMatch(minerals = 200), rules, script, 3L)
    assertEquals(midState.dropoffs.get(player1.value), Some(Vector(initialBaseId)))
    assertEquals(midState.dropoffVersion, 1)

    // Post-completion: both dropoffs are indexed in ascending EntityId order and dropoffVersion advances
    val (doneState, _) =
      Simulation.runScript(initialMatch(minerals = 200), rules, script, BuildTicks.toLong + 3L)
    assertEquals(doneState.dropoffs.get(player1.value), Some(Vector(initialBaseId, expansionId)))
    assertEquals(doneState.dropoffVersion, 2)

    // Destroying one dropoff removes only that entry and bumps dropoffVersion; destroying the last prunes the key
    val (afterFirstDestroy, _) = Reducer.applyDeltas(doneState, Vector(WorldDelta.DestroyEntity(expansionId)), rules)
    assertEquals(afterFirstDestroy.dropoffs.get(player1.value), Some(Vector(initialBaseId)))
    assertEquals(afterFirstDestroy.dropoffVersion, 3)

    val (afterAllDestroyed, _) =
      Reducer.applyDeltas(afterFirstDestroy, Vector(WorldDelta.DestroyEntity(initialBaseId)), rules)
    assertEquals(afterAllDestroyed.dropoffs.get(player1.value), None)
    assert(afterAllDestroyed.dropoffs.isEmpty)
    assertEquals(afterAllDestroyed.dropoffVersion, 4)

  test("worker caches dropoffId with dropoffVersion and invalidates on base destruction or new closer base"):
    val mineralId: EntityId = EntityId(1)
    val farBaseId: EntityId = EntityId(2)
    val nearBaseId: EntityId = EntityId(3)
    val workerId: EntityId = EntityId(4)
    val initial: GameState = GameState.initial(
      Seed,
      Vector(
        PlayerState(player1, 0, 0, 0, 10, 0),
        PlayerState(player2, 0, 0, 0, 10, 0),
      ),
    )

    val script: Map[Tick, Vector[PlayerCommand]] = Map(
      Tick(0L) -> Vector(
        PlayerCommand(
          Tick(0L),
          PlayerId.Neutral,
          CommandPayload.SpawnResourceNode(ResourceKind.Minerals, Vec2.fromInts(4, 10), MineralPatchAmount),
        ),
        PlayerCommand(Tick(0L), player1, CommandPayload.SpawnUnit(baseKind, Vec2.fromInts(18, 10))),
        PlayerCommand(Tick(0L), player1, CommandPayload.SpawnUnit(baseKind, Vec2.fromInts(10, 10))),
        PlayerCommand(Tick(0L), player1, CommandPayload.SpawnUnit(workerKind, Vec2.fromInts(5, 10))),
        // Closer enemy base that must be ignored by player1's worker
        PlayerCommand(Tick(0L), player2, CommandPayload.SpawnUnit(baseKind, Vec2.fromInts(6, 16))),
      ),
      Tick(1L) -> Vector(
        PlayerCommand(
          Tick(1L),
          player1,
          CommandPayload.IssueOrder(Vector(workerId), UnitOrder.Gather(mineralId), queued = false),
        ),
      ),
    )

    // After first gather finishes (~25 ticks), worker caches nearBaseId and current dropoffVersion
    val (returningState, _) = Simulation.runScript(initial, rules, script, 28L)
    val returningHarvester: HarvesterState = returningState.harvesters(workerId.value)
    assertEquals(returningHarvester.dropoffId, Some(nearBaseId))
    assertEquals(returningHarvester.dropoffVersion, returningState.dropoffVersion)

    // Destroy nearBaseId mid-return: next tick updates cached dropoffId + dropoffVersion to farBaseId
    val (withoutNearBase, _) =
      Reducer.applyDeltas(returningState, Vector(WorldDelta.DestroyEntity(nearBaseId)), rules)
    assert(withoutNearBase.dropoffVersion > returningState.dropoffVersion)
    val (afterOneFallbackTick, _) = Simulation.step(withoutNearBase, Vector.empty, rules)
    val reroutedHarvester: HarvesterState = afterOneFallbackTick.harvesters(workerId.value)
    assertEquals(reroutedHarvester.dropoffId, Some(farBaseId))
    assertEquals(reroutedHarvester.dropoffVersion, afterOneFallbackTick.dropoffVersion)

    val (finalState, _) = Simulation.runScript(afterOneFallbackTick, rules, Map.empty, HarvestLoopTicks)
    val deposited: Int = finalState.playerOf(player1).map(_.minerals).getOrElse(0)
    assert(deposited >= 5, s"Expected worker to fall back to far base and deposit minerals, got $deposited")
    assertEquals(finalState.harvesters(workerId.value).dropoffId, Some(farBaseId))
    assertEquals(finalState.harvesters(workerId.value).dropoffVersion, finalState.dropoffVersion)

    // Spawning a new closer base bumps dropoffVersion and causes worker to switch to it on the next cycle
    val closerBasePos: Vec2 = Vec2.fromInts(8, 10)
    val closerBaseId: EntityId = finalState.nextEntityId
    val (withCloserBase, _) =
      Reducer.applyDeltas(finalState, Vector(WorldDelta.SpawnEntity(baseKind, player1, closerBasePos)), rules)
    assert(withCloserBase.dropoffVersion > finalState.dropoffVersion)
    val (switchedState, _) = Simulation.runScript(withCloserBase, rules, Map.empty, HarvestLoopTicks)
    assertEquals(switchedState.harvesters(workerId.value).dropoffId, Some(closerBaseId))
    assertEquals(switchedState.harvesters(workerId.value).dropoffVersion, switchedState.dropoffVersion)

  test("same-tick TrainUnit commands cannot overspend player minerals"):
    val (withBarracks, _) = Simulation.step(
      initialMatch(minerals = MarineCost, supplyCap = 10),
      Vector(PlayerCommand(Tick.Zero, player1, CommandPayload.SpawnUnit(barracksKind, Vec2.fromInts(10, 10)))),
      rules,
    )
    val barracksId: EntityId = EntityId.First
    val (afterTrain, events) = Simulation.step(
      withBarracks,
      Vector(
        PlayerCommand(withBarracks.tick, player1, CommandPayload.TrainUnit(barracksId, marineKind)),
        PlayerCommand(withBarracks.tick, player1, CommandPayload.TrainUnit(barracksId, marineKind)),
      ),
      rules,
    )
    assertEquals(afterTrain.playerOf(player1).map(_.minerals), Some(0))
    assertEquals(afterTrain.producers(barracksId.value).items.size, 1)
    assert(events.contains(GameEvent.InsufficientResources(player1, ResourceKind.Minerals)))

  // ---------------------------------------------------------------------------------------------
  // Rally-to-mineral auto-harvest
  // ---------------------------------------------------------------------------------------------

  private val RallyMineralId: EntityId = EntityId(1)
  private val RallyBaseId: EntityId = EntityId(2)

  /** Tick 0 spawns a mineral patch (id 1) and a Command Base (id 2); tick 1 applies `rally` then trains a worker. */
  private def rallyScript(rally: Vector[(UnitOrder, Boolean)]): Map[Tick, Vector[PlayerCommand]] =
    val rallyCmds: Vector[PlayerCommand] = rally.map: (order, queued) =>
      PlayerCommand(Tick(1L), player1, CommandPayload.IssueOrder(Vector(RallyBaseId), order, queued))
    Map(
      Tick(0L) -> Vector(
        PlayerCommand(
          Tick(0L),
          PlayerId.Neutral,
          CommandPayload.SpawnResourceNode(ResourceKind.Minerals, Vec2.fromInts(4, 10), MineralPatchAmount),
        ),
        PlayerCommand(Tick(0L), player1, CommandPayload.SpawnUnit(baseKind, Vec2.fromInts(10, 10))),
      ),
      Tick(1L) -> (rallyCmds :+ PlayerCommand(Tick(1L), player1, CommandPayload.TrainUnit(RallyBaseId, workerKind))),
    )
  end rallyScript

  private def spawnedWorker(events: Vector[GameEvent]): EntityId =
    events
      .collectFirst:
        case GameEvent.EntitySpawned(id, kind, owner, _) if kind == workerKind && owner == player1 => id
      .getOrElse(fail("Expected a trained worker to spawn"))
  end spawnedWorker

  test("worker trained from a base rallied to a mineral patch is harvesting the tick it spawns"):
    val script: Map[Tick, Vector[PlayerCommand]] = rallyScript(Vector((UnitOrder.Gather(RallyMineralId), false)))
    val spawnTicks: Long = 2L + TrainTicks.toLong
    val (afterSpawn, events) = Simulation.runScript(initialMatch(minerals = WorkerCost), rules, script, spawnTicks)
    val workerId: EntityId = spawnedWorker(events)

    val harvester: Option[HarvesterState] = afterSpawn.harvesters.get(workerId.value)
    assertEquals(harvester.map(_.resourceId), Some(RallyMineralId))
    assert(afterSpawn.orders(workerId.value).current.exists(_.tag == UnitOrder.MoveToTag))

    val (finalState, _) = Simulation.runScript(afterSpawn, rules, Map.empty, HarvestLoopTicks)
    val deposited: Int = finalState.playerOf(player1).map(_.minerals).getOrElse(0)
    assert(deposited >= 5, s"Expected the rallied worker to deposit minerals, got $deposited")

  test("shift-queued MoveTo -> Gather rally makes the worker harvest once it reaches the waypoint"):
    val waypoint: Vec2 = Vec2.fromInts(16, 16)
    val script: Map[Tick, Vector[PlayerCommand]] = rallyScript(
      Vector((UnitOrder.MoveTo(waypoint), false), (UnitOrder.Gather(RallyMineralId), true)),
    )
    val spawnTicks: Long = 2L + TrainTicks.toLong
    val (afterSpawn, events) = Simulation.runScript(initialMatch(minerals = WorkerCost), rules, script, spawnTicks)
    val workerId: EntityId = spawnedWorker(events)

    // The waypoint comes first, so the worker is not harvesting yet and still holds the queued Gather
    assert(!afterSpawn.harvesters.contains(workerId.value))
    assertEquals(
      afterSpawn.orders(workerId.value).orders.map(_.tag),
      Vector(UnitOrder.MoveToTag, UnitOrder.GatherTag),
    )

    val (finalState, _) = Simulation.runScript(afterSpawn, rules, Map.empty, 2L * HarvestLoopTicks)
    assertEquals(finalState.harvesters.get(workerId.value).map(_.resourceId), Some(RallyMineralId))
    val deposited: Int = finalState.playerOf(player1).map(_.minerals).getOrElse(0)
    assert(deposited >= 5, s"Expected the worker to harvest after its waypoint, got $deposited")

  test("a queued Gather on a depleted patch is dropped instead of leaving the worker stuck"):
    val script: Map[Tick, Vector[PlayerCommand]] = rallyScript(
      Vector((UnitOrder.MoveTo(Vec2.fromInts(16, 16)), false), (UnitOrder.Gather(RallyMineralId), true)),
    )
    val spawnTicks: Long = 2L + TrainTicks.toLong
    val (afterSpawn, events) = Simulation.runScript(initialMatch(minerals = WorkerCost), rules, script, spawnTicks)
    val workerId: EntityId = spawnedWorker(events)
    val (depleted, _) =
      Reducer.applyDeltas(afterSpawn, Vector(WorldDelta.DepleteResource(RallyMineralId, MineralPatchAmount)), rules)

    val (finalState, _) = Simulation.runScript(depleted, rules, Map.empty, HarvestLoopTicks)
    assert(!finalState.harvesters.contains(workerId.value))
    val leftover: OrderQueue = finalState.orders(workerId.value)
    assert(leftover.isEmpty, s"Expected an empty queue, got $leftover")

  // ---------------------------------------------------------------------------------------------
  // CancelProduction
  // ---------------------------------------------------------------------------------------------

  private val CancelBarracksId: EntityId = EntityId.First

  /** A completed Barracks (id 1) whose owner has just queued `queued` Marines, spending all of `minerals`. */
  private def barracksWithQueue(minerals: Int, queued: Int): GameState =
    val (withBarracks, _) = Simulation.step(
      initialMatch(minerals = minerals, supplyCap = 10),
      Vector(PlayerCommand(Tick.Zero, player1, CommandPayload.SpawnUnit(barracksKind, Vec2.fromInts(10, 10)))),
      rules,
    )
    val trains: Vector[PlayerCommand] = Vector.fill(queued)(
      PlayerCommand(withBarracks.tick, player1, CommandPayload.TrainUnit(CancelBarracksId, marineKind)),
    )
    val (afterTrain, _) = Simulation.step(withBarracks, trains, rules)
    assertEquals(afterTrain.producers(CancelBarracksId.value).items.size, queued)
    afterTrain
  end barracksWithQueue

  private def cancel(state: GameState, player: PlayerId, slot: Int): PlayerCommand =
    PlayerCommand(state.tick, player, CommandPayload.CancelProduction(CancelBarracksId, slot))
  end cancel

  test("cancelling a queued (not yet started) item refunds its full cost"):
    val queued: GameState = barracksWithQueue(minerals = 2 * MarineCost, queued = 2)
    assertEquals(queued.playerOf(player1).map(_.minerals), Some(0))

    val (afterCancel, events) = Simulation.step(queued, Vector(cancel(queued, player1, 1)), rules)
    assertEquals(afterCancel.playerOf(player1).map(_.minerals), Some(MarineCost))
    assertEquals(afterCancel.producers(CancelBarracksId.value).items.size, 1)
    assert(events.contains(GameEvent.ProductionCancelled(CancelBarracksId, marineKind, player1, MarineCost, 0)))

  test("cancelling the in-progress item also refunds its full cost and promotes the next item"):
    val queued: GameState = barracksWithQueue(minerals = 2 * MarineCost, queued = 2)
    val head: ProductionItem = queued.producers(CancelBarracksId.value).items.head
    assert(head.ticksRemaining < head.totalTicks, "Expected the head item to have started training")

    val (afterCancel, events) = Simulation.step(queued, Vector(cancel(queued, player1, 0)), rules)
    assertEquals(afterCancel.playerOf(player1).map(_.minerals), Some(MarineCost))
    assert(events.contains(GameEvent.ProductionCancelled(CancelBarracksId, marineKind, player1, MarineCost, 0)))
    val remaining: Vector[ProductionItem] = afterCancel.producers(CancelBarracksId.value).items
    assertEquals(remaining.size, 1)
    // The promoted item starts from scratch and begins training this same tick
    assertEquals(remaining.head.ticksRemaining, remaining.head.totalTicks - 1)

  test("same-tick refunds are spendable and queue indices account for earlier commands that tick"):
    val queued: GameState = barracksWithQueue(minerals = 2 * MarineCost, queued = 2)
    val (afterCmds, events) = Simulation.step(
      queued,
      Vector(
        cancel(queued, player1, 1),
        PlayerCommand(queued.tick, player1, CommandPayload.TrainUnit(CancelBarracksId, marineKind)),
        cancel(queued, player1, 1), // the Marine enqueued by the TrainUnit above, not yet started
      ),
      rules,
    )
    assert(!events.exists(_.tag == GameEvent.InsufficientResourcesTag))
    assertEquals(events.count(_.tag == GameEvent.ProductionCancelledTag), 2)
    assertEquals(afterCmds.playerOf(player1).map(_.minerals), Some(MarineCost))
    assertEquals(afterCmds.producers(CancelBarracksId.value).items.size, 1)

  test("CancelProduction rejects out-of-range slots and buildings owned by another player"):
    val queued: GameState = barracksWithQueue(minerals = MarineCost, queued = 1)
    val (afterCmds, events) = Simulation.step(
      queued,
      Vector(cancel(queued, player1, 1), cancel(queued, player1, -1), cancel(queued, player2, 0)),
      rules,
    )
    assertEquals(events.count(_.tag == GameEvent.CommandRejectedTag), 3)
    assert(!events.exists(_.tag == GameEvent.ProductionCancelledTag))
    assertEquals(afterCmds.playerOf(player1).map(_.minerals), Some(0))
    assertEquals(afterCmds.producers(CancelBarracksId.value).items.size, 1)

  test("CancelProduction replays to a bit-identical state and event stream"):
    val queued: GameState = barracksWithQueue(minerals = 3 * MarineCost, queued = 3)
    val script: Map[Tick, Vector[PlayerCommand]] = Map(
      queued.tick -> Vector(cancel(queued, player1, 2), cancel(queued, player1, 0)),
    )
    val (stateA, eventsA) = Simulation.runScript(queued, rules, script, 2L * TrainTicks)
    val (stateB, eventsB) = Simulation.runScript(queued, rules, script, 2L * TrainTicks)
    assertEquals(StateHash.compute(stateA), StateHash.compute(stateB))
    assertEquals(eventsA, eventsB)
    assertEquals(stateA.playerOf(player1).map(_.minerals), Some(2 * MarineCost))

  // ---------------------------------------------------------------------------------------------
  // CancelConstruction
  // ---------------------------------------------------------------------------------------------

  private inline val FactoryMineralRefund = 120 // 80% of FactoryCost
  private inline val FactoryGasRefund = 80 // 80% of FactoryGasCost
  private inline val DepotRefund = 80 // 80% of DepotCost

  private val SiteWorkerId: EntityId = EntityId(1)
  private val SiteId: EntityId = EntityId(3)
  private val SiteAnchor: TileCoord = TileCoord(12, 12)

  /** A worker (id 1), a completed Barracks (id 2) and a just-placed `kind` site (id 3) that spent all resources. */
  private def constructionSite(kind: UnitKindId, minerals: Int, gas: Int): GameState =
    val (ready, _) = Simulation.step(
      initialMatch(minerals = minerals, gas = gas),
      Vector(
        PlayerCommand(Tick.Zero, player1, CommandPayload.SpawnUnit(workerKind, Vec2.fromInts(10, 12))),
        PlayerCommand(Tick.Zero, player1, CommandPayload.SpawnUnit(barracksKind, Vec2.fromInts(5, 5))),
      ),
      rules,
    )
    val (placed, _) = Simulation.step(ready, Vector(placeAtSite(ready, kind)), rules)
    assert(placed.underConstruction.contains(SiteId.value))
    assertEquals(placed.playerOf(player1).map(p => (p.minerals, p.gas)), Some((0, 0)))
    placed
  end constructionSite

  private def placeAtSite(state: GameState, kind: UnitKindId): PlayerCommand =
    PlayerCommand(state.tick, player1, CommandPayload.PlaceBuilding(SiteWorkerId, kind, SiteAnchor))
  end placeAtSite

  private def cancelSite(state: GameState, player: PlayerId, buildingId: EntityId): PlayerCommand =
    PlayerCommand(state.tick, player, CommandPayload.CancelConstruction(buildingId))
  end cancelSite

  test("cancelling construction refunds 80% of minerals and gas and removes the building"):
    val site: GameState = constructionSite(factoryKind, FactoryCost, FactoryGasCost)
    val (after, events) = Simulation.step(site, Vector(cancelSite(site, player1, SiteId)), rules)

    assertEquals(
      after.playerOf(player1).map(p => (p.minerals, p.gas, p.buildingCount)),
      Some((FactoryMineralRefund, FactoryGasRefund, 1)),
    )
    assert(after.entityOf(SiteId).isEmpty)
    assert(!after.underConstruction.contains(SiteId.value))
    assert(after.entityOf(SiteWorkerId).isDefined)
    assert(
      events.contains(
        GameEvent.ConstructionCancelled(SiteId, factoryKind, player1, FactoryMineralRefund, FactoryGasRefund),
      ),
    )

  test("cancelling construction keeps the supply cap and frees the footprint for the same worker to rebuild"):
    val site: GameState = constructionSite(depotKind, DepotCost, gas = 0)
    val siteTile: Int = rules.map.indexOf(SiteAnchor.x, SiteAnchor.y)
    assert(site.dynamicBlocked.contains(siteTile))

    val (after, _) = Simulation.step(site, Vector(cancelSite(site, player1, SiteId)), rules)
    assert(!after.dynamicBlocked.contains(siteTile))
    assert(after.obstacleVersion > site.obstacleVersion)
    assertEquals(after.playerOf(player1).map(p => (p.minerals, p.supplyCap)), Some((DepotRefund, 0)))

    val (funded, _) = Reducer.applyDeltas(after, Vector(WorldDelta.AddResources(player1, DepotCost, 0)), rules)
    val (rebuilt, _) = Simulation.step(funded, Vector(placeAtSite(funded, depotKind)), rules)
    assertEquals(rebuilt.underConstruction.size, 1)

  test("the refund does not depend on construction progress"):
    val site: GameState = constructionSite(depotKind, DepotCost, gas = 0)
    val (almostDone, _) = Simulation.runScript(site, rules, Map.empty, BuildTicks.toLong - 2L)
    assertEquals(almostDone.underConstruction(SiteId.value).ticksRemaining, 1)
    val (after, _) = Simulation.step(almostDone, Vector(cancelSite(almostDone, player1, SiteId)), rules)
    assertEquals(after.playerOf(player1).map(_.minerals), Some(DepotRefund))
    assert(after.entityOf(SiteId).isEmpty)

  test("a repeated same-tick cancel refunds once, and the refund is spendable that tick"):
    val site: GameState = constructionSite(depotKind, DepotCost, gas = 0)
    val (after, events) = Simulation.step(
      site,
      Vector(
        cancelSite(site, player1, SiteId),
        cancelSite(site, player1, SiteId),
        PlayerCommand(site.tick, player1, CommandPayload.TrainUnit(EntityId(2), marineKind)),
      ),
      rules,
    )
    assertEquals(events.count(_.tag == GameEvent.ConstructionCancelledTag), 1)
    assertEquals(events.count(_.tag == GameEvent.CommandRejectedTag), 1)
    assertEquals(after.playerOf(player1).map(_.minerals), Some(DepotRefund - MarineCost))

  test("CancelConstruction rejects completed buildings, units, missing entities, and other players"):
    val site: GameState = constructionSite(depotKind, DepotCost, gas = 0)
    val (after, events) = Simulation.step(
      site,
      Vector(
        cancelSite(site, player1, EntityId(2)),
        cancelSite(site, player1, SiteWorkerId),
        cancelSite(site, player1, EntityId(99)),
        cancelSite(site, player2, SiteId),
      ),
      rules,
    )
    assertEquals(events.count(_.tag == GameEvent.CommandRejectedTag), 4)
    assert(!events.exists(_.tag == GameEvent.ConstructionCancelledTag))
    assertEquals(after.playerOf(player1).map(_.minerals), Some(0))
    assert(after.underConstruction.contains(SiteId.value))

  test("CancelConstruction replays to a bit-identical state and event stream"):
    val site: GameState = constructionSite(factoryKind, FactoryCost, FactoryGasCost)
    val script: Map[Tick, Vector[PlayerCommand]] = Map(site.tick -> Vector(cancelSite(site, player1, SiteId)))
    val (stateA, eventsA) = Simulation.runScript(site, rules, script, BuildTicks.toLong)
    val (stateB, eventsB) = Simulation.runScript(site, rules, script, BuildTicks.toLong)
    assertEquals(stateA, stateB)
    assertEquals(StateHash.compute(stateA), StateHash.compute(stateB))
    assertEquals(eventsA, eventsB)

  // ---------------------------------------------------------------------------------------------
  // Worker saturation: one worker extracts from a node at a time
  // ---------------------------------------------------------------------------------------------

  private inline val SaturationTicks = 400

  /** A Command Base at (12, 10), one node per entry of `nodes` (ids from 1), and `workers` workers all told to gather
    * from the first node. Returns the state right after the gather order, and the worker ids in ascending order.
    */
  private def crowdedMine(nodes: Vector[(ResourceKind, Vec2)], workers: Int): (GameState, Vector[EntityId]) =
    val spawnNodes: Vector[PlayerCommand] = nodes.map: (kind, pos) =>
      PlayerCommand(Tick.Zero, PlayerId.Neutral, CommandPayload.SpawnResourceNode(kind, pos, 10000))
    val spawnBase: PlayerCommand =
      PlayerCommand(Tick.Zero, player1, CommandPayload.SpawnUnit(baseKind, Vec2.fromInts(12, 10)))
    val spawnWorkers: Vector[PlayerCommand] = Vector.tabulate(workers): i =>
      PlayerCommand(Tick.Zero, player1, CommandPayload.SpawnUnit(workerKind, Vec2.fromInts(7, 8 + i)))
    val (spawned, _) = Simulation.step(initialMatch(minerals = 0), (spawnNodes :+ spawnBase) ++ spawnWorkers, rules)

    val workerIds: Vector[EntityId] = Vector.tabulate(workers)(i => EntityId(nodes.size + 2 + i))
    val gather: PlayerCommand = PlayerCommand(
      spawned.tick,
      player1,
      CommandPayload.IssueOrder(workerIds, UnitOrder.Gather(EntityId(1)), queued = false),
    )
    val (ordered, _) = Simulation.step(spawned, Vector(gather), rules)
    assertEquals(ordered.harvesters.size, workers)
    (ordered, workerIds)
  end crowdedMine

  /** The next `ticks` states, one per tick. */
  private def statesAfter(initial: GameState, ticks: Int): Vector[GameState] =
    Vector.iterate(initial, ticks + 1)(state => Simulation.step(state, Vector.empty, rules)._1).tail
  end statesAfter

  private def gatherersPerNode(state: GameState): Map[Int, Int] =
    state.harvesters.values.toVector
      .filter(_.stage.tag == HarvestStage.GatheringTag)
      .groupMapReduce(_.resourceId.value)(_ => 1)(_ + _)
  end gatherersPerNode

  Vector(ResourceKind.Minerals, ResourceKind.Gas).foreach: kind =>
    test(s"only one worker at a time extracts from a $kind node, and waiting workers get their turn"):
      val (initial, workerIds) = crowdedMine(Vector((kind, Vec2.fromInts(4, 10))), workers = 3)
      val states: Vector[GameState] = statesAfter(initial, SaturationTicks)

      states.foreach: state =>
        assert(gatherersPerNode(state).values.forall(_ == 1), s"Shared node at tick ${state.tick.value}")
      val served: Set[Int] = states
        .flatMap(_.harvesters.toVector)
        .collect:
          case (id, h) if h.stage.tag == HarvestStage.GatheringTag => id
        .toSet
      assertEquals(served, workerIds.map(_.value).toSet)

  test("extra workers on one node stop adding income once it is saturated"):
    def income(workers: Int): Int =
      val (initial, _) = crowdedMine(Vector((ResourceKind.Minerals, Vec2.fromInts(4, 10))), workers)
      val (end, _) = Simulation.runScript(initial, rules, Map.empty, SaturationTicks.toLong)
      end.playerOf(player1).fold(0)(_.minerals)
    end income

    val single: Int = income(1)
    val crowded: Int = income(6)
    assert(crowded > single, s"Expected a second worker to help: $single vs $crowded")
    assert(crowded <= SaturationTicks / 20 * 5, s"Income $crowded exceeds one uninterrupted extractor")

  /** Worker 4 is `ticksRemaining` ticks from finishing at patch 1 when worker 5, sent to the same patch, is already in
    * reach. Patch 2 is free and nearby.
    */
  private def contestedPatch(ticksRemaining: Int): GameState =
    val (spawned, _) = Simulation.step(
      initialMatch(minerals = 0),
      Vector(Vec2.fromInts(4, 10), Vec2.fromInts(4, 13)).map(pos =>
        PlayerCommand(
          Tick.Zero,
          PlayerId.Neutral,
          CommandPayload.SpawnResourceNode(ResourceKind.Minerals, pos, MineralPatchAmount),
        ),
      ) ++ Vector(
        PlayerCommand(Tick.Zero, player1, CommandPayload.SpawnUnit(baseKind, Vec2.fromInts(12, 10))),
        PlayerCommand(Tick.Zero, player1, CommandPayload.SpawnUnit(workerKind, Vec2.fromInts(4, 9))),
        PlayerCommand(Tick.Zero, player1, CommandPayload.SpawnUnit(workerKind, Vec2.fromInts(5, 10))),
      ),
      rules,
    )
    def harvester(stage: HarvestStage): Option[HarvesterState] =
      Some(HarvesterState(EntityId(1), None, None, 0, stage, dropoffVersion = 0))
    end harvester
    val (contested, _) = Reducer.applyDeltas(
      spawned,
      Vector(
        WorldDelta.SetHarvesterState(EntityId(4), harvester(HarvestStage.Gathering(ticksRemaining))),
        WorldDelta.SetHarvesterState(EntityId(5), harvester(HarvestStage.MovingToResource)),
      ),
      rules,
    )
    contested
  end contestedPatch

  test("a worker leaves for a free patch when the one extracting is at most halfway through"):
    Vector(20, 10).foreach: ticksRemaining =>
      val (after, _) = Simulation.step(contestedPatch(ticksRemaining), Vector.empty, rules)
      assertEquals(after.harvesters(5).resourceId, EntityId(2), s"ticksRemaining = $ticksRemaining")

  test("a worker waits and takes over when the one extracting is more than halfway through"):
    val states: Vector[GameState] = statesAfter(contestedPatch(ticksRemaining = 9), 10)
    assert(states.forall(_.harvesters(5).resourceId == EntityId(1)))
    assert(states.init.forall(_.harvesters(5).stage.tag == HarvestStage.MovingToResourceTag))
    assertEquals(states.last.harvesters(5).stage.tag, HarvestStage.GatheringTag)

  test("workers sent to one mineral patch fan out over nearby patches"):
    val patches: Vector[(ResourceKind, Vec2)] =
      Vector(10, 8, 12).map(y => (ResourceKind.Minerals, Vec2.fromInts(4, y)))
    val (initial, _) = crowdedMine(patches, workers = 6)
    val states: Vector[GameState] = statesAfter(initial, SaturationTicks)
    assert(states.forall(gatherersPerNode(_).values.forall(_ == 1)))
    assertEquals(states.map(gatherersPerNode(_).size).max, 3)

  test("a worker at a busy patch ignores geysers and mineral patches that are too far away"):
    val nodes: Vector[(ResourceKind, Vec2)] = Vector(
      (ResourceKind.Minerals, Vec2.fromInts(4, 10)),
      (ResourceKind.Gas, Vec2.fromInts(4, 13)),
      (ResourceKind.Minerals, Vec2.fromInts(20, 10)),
    )
    val (initial, _) = crowdedMine(nodes, workers = 3)
    statesAfter(initial, SaturationTicks).foreach: state =>
      assert(state.harvesters.values.forall(_.resourceId == EntityId(1)))

  test("workers never leave a busy geyser, even with a free one nearby"):
    val geysers: Vector[(ResourceKind, Vec2)] =
      Vector(10, 13).map(y => (ResourceKind.Gas, Vec2.fromInts(4, y)))
    val (initial, _) = crowdedMine(geysers, workers = 3)
    statesAfter(initial, SaturationTicks).foreach: state =>
      assert(state.harvesters.values.forall(_.resourceId == EntityId(1)))

  test("crowded mining replays to a bit-identical state and event stream"):
    val patches: Vector[(ResourceKind, Vec2)] =
      Vector(10, 8, 12).map(y => (ResourceKind.Minerals, Vec2.fromInts(4, y)))
    val (initial, _) = crowdedMine(patches, workers = 8)
    val (stateA, eventsA) = Simulation.runScript(initial, rules, Map.empty, SaturationTicks.toLong)
    val (stateB, eventsB) = Simulation.runScript(initial, rules, Map.empty, SaturationTicks.toLong)
    assertEquals(stateA, stateB)
    assertEquals(StateHash.compute(stateA), StateHash.compute(stateB))
    assertEquals(eventsA, eventsB)

end EconomySuite
