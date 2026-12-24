package bluesky.core.sim

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.*
import bluesky.core.world.{ StaticMap, Tile }
import munit.FunSuite

final class BuildingMemorySuite extends FunSuite:

  private inline val Seed = 11L
  private inline val MapSize = 40
  private inline val DepotCost = 100
  private inline val BuildTicks = 60
  private inline val Sight = 5

  private val player1: PlayerId = PlayerId(1)
  private val player2: PlayerId = PlayerId(2)
  private val workerKind: UnitKindId = UnitKindId(1)
  private val depotKind: UnitKindId = UnitKindId(10)

  private val worker: UnitSpec = UnitSpec(
    kind = workerKind,
    name = "Worker",
    maxHp = Fixed.fromInt(45),
    moveSpeed = Fixed.fromInt(4),
    radius = Fixed.fromRatio(1L, 3L),
    supplyCost = 1,
    layer = MovementLayer.Ground,
    isWorker = true,
    sightRange = Fixed.fromInt(Sight),
  )
  private val depot: UnitSpec = UnitSpec(
    kind = depotKind,
    name = "Supply Depot",
    maxHp = Fixed.fromInt(400),
    moveSpeed = Fixed.Zero,
    radius = Fixed.One,
    supplyCost = 0,
    layer = MovementLayer.Ground,
    mineralCost = DepotCost,
    buildTicks = BuildTicks,
    footprintTiles = 2,
    sightRange = Fixed.fromInt(Sight),
  )
  private val rules: GameRules = GameRules.fromSpecs(Seq(worker, depot), StaticMap.open(MapSize, MapSize))

  private val WorkerId: EntityId = EntityId(2)
  private val ScoutId: EntityId = EntityId(3)
  private val DepotId: EntityId = EntityId(4)
  private val DepotAnchor: TileCoord = TileCoord(23, 23)
  private val UnseenAnchor: TileCoord = TileCoord(33, 33)
  private val Near: Vec2 = Vec2.fromInts(21, 24)
  private val Away: Vec2 = Vec2.fromInts(8, 30)
  // Sees the western column of the depot's tiles, but not its center.
  private val AtEdge: Vec2 = Vec2.fromInts(18, 24)

  /** A depot, a worker and a scout of player 1, and two depots of player 2: one next to the scout, one never seen. */
  private def seen(in: GameRules): GameState =
    def spawn(owner: PlayerId, kind: UnitKindId, at: Vec2): PlayerCommand =
      PlayerCommand(Tick.Zero, owner, CommandPayload.SpawnUnit(kind, at))
    end spawn
    val initial: GameState = GameState.initial(
      Seed,
      Vector(PlayerState(player1, DepotCost, 0, 0, 20, 0), PlayerState(player2, 0, 0, 0, 20, 0)),
    )
    val spawns: Vector[PlayerCommand] = Vector(
      spawn(player1, depotKind, Vec2.fromInts(6, 6)),
      spawn(player1, workerKind, Vec2.fromInts(6, 12)),
      spawn(player1, workerKind, Near),
      spawn(player2, depotKind, Vec2.fromInts(24, 24)),
      spawn(player2, depotKind, Vec2.fromInts(34, 34)),
    )
    Simulation.step(initial, spawns, in)._1
  end seen

  private def step(state: GameState, in: GameRules = rules): GameState = Simulation.step(state, Vector.empty, in)._1

  /** Puts the scout somewhere else and updates what player 1 sees. */
  private def scoutAt(state: GameState, at: Vec2, in: GameRules = rules): GameState =
    val scout: EntityBase = state.entities(ScoutId.value)
    val moved: EntityBase = scout.copy(transform = scout.transform.copy(position = at))
    step(state.copy(entities = state.entities.updated(ScoutId.value, moved)), in)
  end scoutAt

  private def destroyed(state: GameState, in: GameRules = rules): GameState =
    val (without, _) = Reducer.applyDeltas(state, Vector(WorldDelta.DestroyEntity(DepotId)), in)
    step(without, in)
  end destroyed

  private def placeAt(state: GameState, anchor: TileCoord, in: GameRules = rules): (GameState, Vector[GameEvent]) =
    val place: CommandPayload = CommandPayload.PlaceBuilding(WorkerId, depotKind, anchor, queued = false)
    Simulation.step(state, Vector(PlayerCommand(state.tick, player1, place)), in)
  end placeAt

  private def minerals(state: GameState): Int = state.playerOf(player1).get.minerals

  private def memory(state: GameState): Map[Int, RememberedBuilding] = state.rememberedBuildings(player1.value)

  test("a building cannot be placed on a remembered one, whether or not that still stands"):
    val inFog: GameState = scoutAt(seen(rules), Away)
    val gone: GameState = destroyed(inFog)
    assert(!inFog.fogOfWar(player1.value).isPositionVisible(Vec2.fromInts(24, 24)))
    assert(Placement.canPlace(gone, rules.map, depot, DepotAnchor), "The ground is really free")
    assertEquals(
      PlayerKnowledge.blockedTiles(gone, rules.map, player1),
      PlayerKnowledge.blockedTiles(inFog, rules.map, player1),
    )
    Vector(inFog, gone).foreach: state =>
      val (refused, events) = placeAt(state, DepotAnchor)
      assertEquals(events, Vector(GameEvent.PlacementBlocked(player1, DepotAnchor, refused = true)))
      assertEquals(minerals(refused), DepotCost)

  test("a building that was never seen does not refuse the command"):
    val (ordered, events) = placeAt(scoutAt(seen(rules), Away), UnseenAnchor)
    assertEquals(events.map(_.tag), Vector(GameEvent.OrderIssuedTag))
    assertEquals(minerals(ordered), 0)

  test("a destroyed building is forgotten when its place is seen again, even only a part of it"):
    val gone: GameState = destroyed(scoutAt(seen(rules), Away))
    Vector(Near, AtEdge).foreach: position =>
      val corrected: GameState = scoutAt(scoutAt(gone, position), Away)
      assertEquals(memory(corrected).keySet, Set.empty[Int])
      assertEquals(minerals(placeAt(corrected, DepotAnchor)._1), 0)

  test("a building that still stands stays remembered when only a part of it is seen"):
    val atEdge: GameState = scoutAt(scoutAt(seen(rules), Away), AtEdge)
    assert(atEdge.fogOfWar(player1.value).isVisible(DepotAnchor.x, 24))
    assert(!atEdge.fogOfWar(player1.value).isVisible(24, 24))
    assertEquals(memory(atEdge).keySet, Set(DepotId.value))

  test("a building destroyed in sight is forgotten at once"):
    assertEquals(memory(destroyed(seen(rules))).keySet, Set.empty[Int])

  test("a remembered building is in the way of a site behind it, one that was never seen is not"):
    // A wall whose only gap is filled by the depot.
    val walled: GameRules = rules.copy(map = StaticMap.fromBuilder(MapSize, MapSize): (x, y) =>
      val isWall: Boolean = (x == 23 || x == 24) && y != 23 && y != 24
      if isWall then Tile.wallAt(0) else Tile.openAt(0))
    val behind: TileCoord = TileCoord(30, 20)
    val inFog: GameState = scoutAt(seen(walled), Away, walled)
    Vector(inFog, destroyed(inFog, walled)).foreach: state =>
      val (refused, events) = placeAt(state, behind, walled)
      assertEquals(events, Vector(GameEvent.SiteUnreachable(player1, behind, refused = true)))
      assertEquals(minerals(refused), DepotCost)

    val neverSeen: GameState = inFog.copy(rememberedBuildings = inFog.rememberedBuildings.removed(player1.value))
    assertEquals(minerals(placeAt(neverSeen, behind, walled)._1), 0)

  test("a building is remembered as last seen until it is seen again"):
    val initial: GameState = seen(rules)
    val site: ConstructionState = ConstructionState(BuildTicks, BuildTicks, DepotAnchor, builderId = None)
    val building: GameState =
      step(initial.copy(underConstruction = initial.underConstruction.updated(DepotId.value, site)))
    val inFog: GameState = scoutAt(building, Away)
    val lastSeen: RememberedBuilding = memory(inFog)(DepotId.value)
    assertEquals(lastSeen.construction, Some(site))

    val changes: Vector[WorldDelta] = Vector(
      WorldDelta.DealDamage(DepotId, Fixed.fromInt(100), player1),
      WorldDelta.SetConstructionState(DepotId, None),
    )
    val changed: GameState = step(Reducer.applyDeltas(inFog, changes, rules)._1)
    assertEquals(memory(changed)(DepotId.value), lastSeen)

    val updated: RememberedBuilding = memory(scoutAt(changed, Near))(DepotId.value)
    assertEquals(updated.vitals.hp, Fixed.fromInt(300))
    assertEquals(updated.construction, None)

  test("each player only remembers enemy buildings they have seen themselves"):
    val state: GameState = scoutAt(seen(rules), Away)
    assertEquals(memory(state).keySet, Set(DepotId.value))
    assertEquals(state.rememberedBuildings(player2.value).keySet, Set.empty[Int])

  test("StateHash covers remembered buildings"):
    val gone: GameState = destroyed(scoutAt(seen(rules), Away))
    val forgotten: GameState = gone.copy(rememberedBuildings = gone.rememberedBuildings.removed(player1.value))
    assertNotEquals(StateHash.compute(gone), StateHash.compute(forgotten))

  test("scouting, losing sight and correcting the memory replay bit-identically"):
    val initial: GameState = seen(rules)
    def at(offset: Long, payload: CommandPayload): (Tick, Vector[PlayerCommand]) =
      val tick: Tick = Tick(initial.tick.value + offset)
      tick -> Vector(PlayerCommand(tick, player1, payload))
    end at
    def moveScout(to: Vec2): CommandPayload =
      CommandPayload.IssueOrder(Vector(ScoutId), UnitOrder.MoveTo(to), queued = false)
    end moveScout
    val script: Map[Tick, Vector[PlayerCommand]] = Map(
      at(0L, moveScout(Away)),
      at(120L, CommandPayload.DebugDealDamage(DepotId, Fixed.fromInt(400))),
      at(130L, CommandPayload.PlaceBuilding(WorkerId, depotKind, DepotAnchor, queued = false)),
      at(140L, moveScout(Near)),
      at(260L, CommandPayload.PlaceBuilding(WorkerId, depotKind, DepotAnchor, queued = false)),
    )
    val (stateA, eventsA) = Simulation.runScript(initial, rules, script, 500L)
    val (stateB, eventsB) = Simulation.runScript(initial, rules, script, 500L)
    // Refused from memory at first, and built once the scout has seen that the place is free.
    assertEquals(eventsA.count(_.tag == GameEvent.PlacementBlockedTag), 1)
    assertEquals(eventsA.count(_.tag == GameEvent.BuildingCompletedTag), 1)
    assertEquals(stateA, stateB)
    assertEquals(StateHash.compute(stateA), StateHash.compute(stateB))
    assertEquals(eventsA, eventsB)

end BuildingMemorySuite
