package bluesky.core.sim

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.*
import bluesky.core.util.{ IntPairs, SortedVector }
import bluesky.core.world.{ FlowField, FlowFieldCache, SpatialGrid }
import munit.FunSuite
import scala.collection.immutable.IntMap

final class ReducerSuite extends FunSuite:

  private inline val DefaultSeed = 99L
  private inline val InitialMinerals = 500
  private inline val InitialGas = 200
  private inline val InitialSupplyCap = 20
  private inline val ExpectedGameStateArity = 24

  private val player1: PlayerId = PlayerId(1)
  private val player2: PlayerId = PlayerId(2)
  private val workerKind: UnitKindId = UnitKindId(1)
  private val marineKind: UnitKindId = UnitKindId(2)
  private val barracksKind: UnitKindId = UnitKindId(3)
  private val instantDepotKind: UnitKindId = UnitKindId(4)

  private val rules: GameRules = GameRules.fromSpecs(
    Seq(
      UnitSpec(
        kind = workerKind,
        name = "Worker",
        maxHp = Fixed.fromInt(45),
        moveSpeed = Fixed.fromInt(3),
        radius = Fixed.fromRatio(3L, 8L),
        supplyCost = 1,
        isWorker = true,
        layer = MovementLayer.Ground,
      ),
      UnitSpec(
        kind = marineKind,
        name = "Marine",
        maxHp = Fixed.fromInt(50),
        moveSpeed = Fixed.fromInt(3),
        radius = Fixed.fromRatio(3L, 8L),
        supplyCost = 1,
        layer = MovementLayer.Ground,
      ),
      UnitSpec(
        kind = barracksKind,
        name = "Barracks",
        maxHp = Fixed.fromInt(500),
        moveSpeed = Fixed.Zero,
        radius = Fixed.fromRatio(3L, 2L),
        supplyCost = 0,
        footprintTiles = 3,
        buildTicks = 10,
        trainableKinds = Vector(marineKind),
        layer = MovementLayer.Ground,
      ),
      UnitSpec(
        kind = instantDepotKind,
        name = "InstantDepot",
        maxHp = Fixed.fromInt(200),
        moveSpeed = Fixed.Zero,
        radius = Fixed.One,
        supplyCost = 0,
        footprintTiles = 2,
        buildTicks = 0,
        supplyProvided = 8,
        isDropoff = true,
        layer = MovementLayer.Ground,
      ),
    ),
  )

  private def initialState: GameState =
    GameState.initial(
      seed = DefaultSeed,
      players = Vector(
        PlayerState(player1, InitialMinerals, InitialGas, 0, InitialSupplyCap, 0),
        PlayerState(player2, InitialMinerals, InitialGas, 0, InitialSupplyCap, 0),
      ),
    )
  end initialState

  test("GameState productArity guard keeps Reducer.StateAccumulator in sync with GameState fields"):
    assertEquals(
      initialState.productArity,
      ExpectedGameStateArity,
      "GameState field count changed — update Reducer.StateAccumulator to preserve all fields!",
    )

  test("empty delta batch returns the exact initial GameState reference with zero events"):
    val state: GameState = initialState
    val (next, events) = Reducer.applyDeltas(state, Vector.empty, rules)
    assert(next eq state)
    assertEquals(events, Vector.empty)

  test("no-op deltas return the exact initial GameState reference"):
    val state: GameState = initialState
    val missingId: EntityId = EntityId(999)
    val noOps: Vector[WorldDelta] = Vector(
      WorldDelta.SetOrderQueue(missingId, OrderQueue.Empty),
      WorldDelta.SetCombatState(missingId, CombatState.Ready),
      WorldDelta.SetProductionQueue(missingId, ProductionQueue.Empty),
      WorldDelta.EnqueueProduction(missingId, ProductionItem(marineKind, 5, 5)),
      WorldDelta.SetRallyPoint(missingId, None, Vector.empty, queued = false),
      WorldDelta.SetHarvesterState(missingId, None),
      WorldDelta.SetCargo(missingId, None),
      WorldDelta.SetCargo(missingId, Some(Cargo(ResourceKind.Gas, 5))),
      WorldDelta.DepleteResource(missingId, 5, player1),
      WorldDelta.DealDamage(missingId, Fixed.fromInt(10), player2),
      WorldDelta.DestroyEntity(missingId),
    )
    val (next, events) = Reducer.applyDeltas(state, noOps, rules)
    assert(next eq state)
    assertEquals(events, Vector.empty)

  test("single-delta fast paths update target fields with empty events"):
    val s0: GameState = initialState
    val grid: SpatialGrid = SpatialGrid.build(rules.map.width, rules.map.height, s0.entities)
    val (s1, e1) = Reducer.applyDeltas(s0, Vector(WorldDelta.SetSpatialGrid(grid)), rules)
    assertEquals(s1.spatialGrid, grid)
    assertEquals(e1, Vector.empty)

    val vision: PlayerVision = VisionPhase.runForPlayer(player1, s1, rules)
    val (s2, e2) = Reducer.applyDeltas(s1, Vector(VisionPhase.merge(Vector(player1.value -> vision))), rules)
    assertEquals(s2.fogOfWar, IntMap(player1.value -> vision.grid))
    assertEquals(s2.rememberedBuildings, IntMap(player1.value -> vision.rememberedBuildings))
    assertEquals(e2, Vector.empty)

    val goal: TileCoord = TileCoord(4, 4)
    val field: FlowField = FlowField.compute(rules.map, s2.dynamicBlocked, goal)
    val caches: IntMap[FlowFieldCache] =
      IntMap(
        player1.value -> FlowFieldCache.Empty.putAll(
          s2.tick.value,
          Vector(field),
          SortedVector.fromSorted(Vector(0)),
          rules.map,
        ),
      )
    val (s3, e3) = Reducer.applyDeltas(s2, Vector(WorldDelta.SetFlowFieldCaches(caches)), rules)
    assertEquals(s3.flowFieldCaches, caches)
    assertEquals(e3, Vector.empty)

    val (s4, e4) = Reducer.applyDeltas(s3, Vector(WorldDelta.BatchUpdateProjectiles(IntMap.empty)), rules)
    assertEquals(s4.projectiles, IntMap.empty)
    assertEquals(e4, Vector.empty)

    val (s5, e5) = Reducer.applyDeltas(s4, Vector(WorldDelta.AdvanceTick), rules)
    assertEquals(s5.tick, Tick(1L))
    assertEquals(e5, Vector.empty)

  test("applying a multi-delta batch matches applying each delta one-by-one bit-identically"):
    val s0: GameState = initialState
    val workerId: EntityId = EntityId(1)
    val marineId: EntityId = EntityId(2)
    val resourceId: EntityId = EntityId(3)
    val barracksId: EntityId = EntityId(4)
    val depotId: EntityId = EntityId(5)

    val deltas: Vector[WorldDelta] = Vector(
      WorldDelta.SpawnEntity(workerKind, player1, Vec2.fromInts(6, 6)),
      WorldDelta.SpawnEntity(marineKind, player2, Vec2.fromInts(12, 12)),
      WorldDelta.SpawnResource(ResourceKind.Minerals, Vec2.fromInts(4, 4), 100),
      WorldDelta.SpendResources(player1, 150, 25),
      WorldDelta.AddResources(player1, 50, 10),
      WorldDelta.StartBuilding(barracksKind, player1, TileCoord(10, 10), Some(workerId)),
      WorldDelta.StartBuilding(instantDepotKind, player1, TileCoord(16, 10), Some(workerId)),
      WorldDelta.SetConstructionState(barracksId, Some(ConstructionState(5, 10, TileCoord(10, 10), Some(workerId)))),
      WorldDelta.SetConstructionState(barracksId, None),
      WorldDelta.EnqueueProduction(barracksId, ProductionItem(marineKind, 10, 10)),
      WorldDelta.SetRallyPoint(
        barracksId,
        Some(Vec2.fromInts(14, 14)),
        Vector(UnitOrder.MoveTo(Vec2.fromInts(14, 14))),
        queued = false,
      ),
      WorldDelta.SetHarvesterState(
        workerId,
        Some(HarvesterState(resourceId, None, HarvestStage.MovingToResource, dropoffVersion = 0)),
      ),
      WorldDelta.SetCargo(workerId, Some(Cargo(ResourceKind.Minerals, 5))),
      WorldDelta.DepleteResource(resourceId, 10, player1),
      WorldDelta.SetOrderQueue(marineId, OrderQueue(Vector(UnitOrder.MoveTo(Vec2.fromInts(15, 15))))),
      WorldDelta.BatchUpdateMovement(
        transforms = IntPairs.single(
          marineId.value,
          Transform(Vec2.fromInts(13, 13), Fixed.One, Fixed.fromRatio(3L, 8L)),
        ),
        velocities = IntPairs.single(marineId.value, Vec2.fromInts(1, 0)),
        orders = IntPairs.single(marineId.value, OrderQueue.Empty),
      ),
      WorldDelta.SetCombatState(marineId, CombatState(cooldownTicks = 8, targetId = Some(workerId))),
      WorldDelta.SpawnProjectile(
        owner = player2,
        startPos = Vec2.fromInts(13, 13),
        targetPos = Vec2.fromInts(6, 6),
        targetId = Some(workerId),
        speed = Fixed.fromInt(8),
        damage = Fixed.fromInt(12),
        splashRadius = Fixed.Zero,
      ),
      WorldDelta.DealDamage(workerId, Fixed.fromInt(15), player2),
      WorldDelta.DestroyEntity(depotId),
      WorldDelta.SetMatchOutcome(MatchOutcome.Won(player1)),
      WorldDelta.AdvanceTick,
    )

    val (batchedState, batchedEvents) = Reducer.applyDeltas(s0, deltas, rules)

    val stepByStepEvents = Vector.newBuilder[GameEvent]
    val stepByStepState: GameState =
      deltas.foldLeft(s0): (acc, delta) =>
        val (next, emitted) = Reducer.applyDeltas(acc, Vector(delta), rules)
        stepByStepEvents ++= emitted
        next

    assertEquals(batchedState, stepByStepState)
    assertEquals(StateHash.compute(batchedState), StateHash.compute(stepByStepState))
    assertEquals(batchedEvents, stepByStepEvents.result())

  test("canPlaceFootprint rejects out-of-bounds and dynamically blocked footprints"):
    val map = rules.map
    val emptyBlocked = scala.collection.immutable.BitSet.empty
    assert(Reducer.canPlaceFootprint(emptyBlocked, map, TileCoord(0, 0), 3))
    assert(Reducer.canPlaceFootprint(emptyBlocked, map, TileCoord(map.width - 3, map.height - 3), 3))
    assert(!Reducer.canPlaceFootprint(emptyBlocked, map, TileCoord(-1, 0), 3))
    assert(!Reducer.canPlaceFootprint(emptyBlocked, map, TileCoord(0, -1), 3))
    assert(!Reducer.canPlaceFootprint(emptyBlocked, map, TileCoord(map.width - 2, 0), 3))
    assert(!Reducer.canPlaceFootprint(emptyBlocked, map, TileCoord(0, map.height - 2), 3))

    val blockedCenter = emptyBlocked + map.indexOf(5, 5)
    assert(!Reducer.canPlaceFootprint(blockedCenter, map, TileCoord(3, 3), 3))
    assert(Reducer.canPlaceFootprint(blockedCenter, map, TileCoord(6, 3), 3))

  test("out-of-order dropoff completion keeps per-player dropoffs sorted in ascending EntityId order"):
    val slowBaseKind: UnitKindId = UnitKindId(5)
    val customRules: GameRules = GameRules.fromSpecs(
      rules.unitSpecs.values.toSeq :+ UnitSpec(
        kind = slowBaseKind,
        name = "SlowBase",
        maxHp = Fixed.fromInt(500),
        moveSpeed = Fixed.Zero,
        radius = Fixed.One,
        supplyCost = 0,
        footprintTiles = 2,
        buildTicks = 10,
        isDropoff = true,
        layer = MovementLayer.Ground,
      ),
    )
    val slowBaseId: EntityId = EntityId(1)
    val fastBaseId: EntityId = EntityId(2)
    val (afterStarts, _) = Reducer.applyDeltas(
      initialState,
      Vector(
        WorldDelta.StartBuilding(slowBaseKind, player1, TileCoord(2, 2), None),
        WorldDelta.StartBuilding(instantDepotKind, player1, TileCoord(8, 2), None),
      ),
      customRules,
    )
    assertEquals(afterStarts.dropoffs.get(player1.value), Some(Vector(fastBaseId)))

    val (afterSlowCompletes, _) = Reducer.applyDeltas(
      afterStarts,
      Vector(WorldDelta.SetConstructionState(slowBaseId, None)),
      customRules,
    )
    assertEquals(afterSlowCompletes.dropoffs.get(player1.value), Some(Vector(slowBaseId, fastBaseId)))

  test("the buildings of each player are listed from the start of their construction until they are destroyed"):
    val (started, _) = Reducer.applyDeltas(
      initialState,
      Vector(
        WorldDelta.SpawnEntity(marineKind, player1, Vec2.fromInts(2, 2)),
        WorldDelta.SpawnEntity(barracksKind, player1, Vec2.fromInts(6, 6)),
        WorldDelta.StartBuilding(instantDepotKind, player2, TileCoord(20, 6), None),
        WorldDelta.StartBuilding(barracksKind, player1, TileCoord(12, 6), None),
      ),
      rules,
    )
    val (spawned, depot, unfinished) = (EntityId(2), EntityId(3), EntityId(4))
    assert(started.underConstruction.contains(unfinished.value))
    assertEquals(
      started.buildings,
      IntMap(player1.value -> Vector(spawned, unfinished), player2.value -> Vector(depot)),
    )

    val (finished, _) = Reducer.applyDeltas(started, Vector(WorldDelta.SetConstructionState(unfinished, None)), rules)
    assertEquals(finished.buildings, started.buildings)

    val destroyed: Vector[WorldDelta] = Vector(EntityId(1), spawned, depot).map(WorldDelta.DestroyEntity(_))
    val (remaining, _) = Reducer.applyDeltas(finished, destroyed, rules)
    assertEquals(remaining.buildings, IntMap(player1.value -> Vector(unfinished)))

  test("PlayerState.buildingCount stays in sync across spawn, start, complete, and destroy"):
    val (afterSpawn, _) = Reducer.applyDeltas(
      initialState,
      Vector(
        WorldDelta.SpawnEntity(marineKind, player1, Vec2.fromInts(2, 2)),
        WorldDelta.SpawnEntity(instantDepotKind, player1, Vec2.fromInts(6, 6)),
        WorldDelta.StartBuilding(barracksKind, player1, TileCoord(12, 6), None),
        WorldDelta.StartBuilding(instantDepotKind, player2, TileCoord(20, 6), None),
      ),
      rules,
    )
    assertEquals(afterSpawn.playerOf(player1).map(_.buildingCount), Some(2))
    assertEquals(afterSpawn.playerOf(player2).map(_.buildingCount), Some(1))

    val barracksId: EntityId = EntityId(3)
    val (afterComplete, _) = Reducer.applyDeltas(
      afterSpawn,
      Vector(WorldDelta.SetConstructionState(barracksId, None)),
      rules,
    )
    assertEquals(afterComplete.playerOf(player1).map(_.buildingCount), Some(2))

    val (afterDestroy, destroyEvents) = Reducer.applyDeltas(
      afterComplete,
      Vector(
        WorldDelta.DestroyEntity(EntityId(1)), // marine: should not decrement buildingCount
        WorldDelta.DestroyEntity(barracksId),
        WorldDelta.DestroyEntity(EntityId(4)), // player2's instant depot
      ),
      rules,
    )
    assertEquals(afterDestroy.playerOf(player1).map(_.buildingCount), Some(1))
    assertEquals(afterDestroy.playerOf(player2).map(_.buildingCount), Some(0))
    assertEquals(afterDestroy.outcome, MatchOutcome.Won(player1))
    assert(destroyEvents.contains(GameEvent.MatchEnded(MatchOutcome.Won(player1))))

  test("SetMatchOutcome transitions Ongoing exactly once and ignores Ongoing or later outcomes"):
    val (stillOngoing, noEvents) =
      Reducer.applyDeltas(initialState, Vector(WorldDelta.SetMatchOutcome(MatchOutcome.Ongoing)), rules)
    assertEquals(stillOngoing.outcome, MatchOutcome.Ongoing)
    assertEquals(noEvents, Vector.empty)

    val (drawn, drawEvents) =
      Reducer.applyDeltas(initialState, Vector(WorldDelta.SetMatchOutcome(MatchOutcome.Draw)), rules)
    assertEquals(drawn.outcome, MatchOutcome.Draw)
    assertEquals(drawEvents, Vector(GameEvent.MatchEnded(MatchOutcome.Draw)))

    val (afterLateWin, lateEvents) =
      Reducer.applyDeltas(drawn, Vector(WorldDelta.SetMatchOutcome(MatchOutcome.Won(player1))), rules)
    assertEquals(afterLateWin.outcome, MatchOutcome.Draw)
    assertEquals(lateEvents, Vector.empty)

  test("destroying both players' last buildings in one batch ends the match in a Draw"):
    val (spawned, _) = Reducer.applyDeltas(
      initialState,
      Vector(
        WorldDelta.SpawnEntity(instantDepotKind, player1, Vec2.fromInts(6, 6)),
        WorldDelta.SpawnEntity(instantDepotKind, player2, Vec2.fromInts(20, 6)),
      ),
      rules,
    )
    val (afterDestroy, events) = Reducer.applyDeltas(
      spawned,
      Vector(WorldDelta.DestroyEntity(EntityId(1)), WorldDelta.DestroyEntity(EntityId(2))),
      rules,
    )
    assertEquals(afterDestroy.outcome, MatchOutcome.Draw)
    assertEquals(events.filter(_.tag == GameEvent.MatchEndedTag), Vector(GameEvent.MatchEnded(MatchOutcome.Draw)))

end ReducerSuite
