package bluesky.core.sim

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.*
import bluesky.core.world.{ StaticMap, Tile }
import munit.FunSuite
import scala.collection.immutable.IntMap

final class ConstructionSuite extends FunSuite:

  private inline val Seed = 7L
  private inline val MapSize = 32
  private inline val BuildTicks = 60
  private inline val WalkTicks = 80
  private inline val DepotCost = 100
  private inline val RefineryCost = 75
  private inline val PylonCost = 100

  private val player1: PlayerId = PlayerId(1)
  private val player2: PlayerId = PlayerId(2)
  private val workerKind: UnitKindId = UnitKindId(1)
  private val marineKind: UnitKindId = UnitKindId(2)
  private val baseKind: UnitKindId = UnitKindId(10)
  private val depotKind: UnitKindId = UnitKindId(11)
  private val refineryKind: UnitKindId = UnitKindId(12)
  private val pylonKind: UnitKindId = UnitKindId(13)

  private def unit(kind: UnitKindId, name: String, isWorker: Boolean): UnitSpec =
    UnitSpec(
      kind = kind,
      name = name,
      maxHp = Fixed.fromInt(45),
      moveSpeed = Fixed.fromInt(4),
      radius = Fixed.fromRatio(1L, 3L),
      supplyCost = 1,
      layer = MovementLayer.Ground,
      isWorker = isWorker,
    )
  end unit

  private def building(kind: UnitKindId, name: String, footprint: Int, cost: Int): UnitSpec =
    UnitSpec(
      kind = kind,
      name = name,
      maxHp = Fixed.fromInt(400),
      moveSpeed = Fixed.Zero,
      radius = Fixed.fromRatio(footprint.toLong, 2L),
      supplyCost = 0,
      layer = MovementLayer.Ground,
      mineralCost = cost,
      buildTicks = BuildTicks,
      footprintTiles = footprint,
    )
  end building

  private val rules: GameRules = GameRules.fromSpecs(
    Seq(
      unit(workerKind, "Worker", isWorker = true),
      unit(marineKind, "Marine", isWorker = false),
      building(baseKind, "Command Base", footprint = 4, cost = 400).copy(isDropoff = true),
      building(depotKind, "Supply Depot", footprint = 2, cost = DepotCost),
      building(refineryKind, "Refinery", footprint = 3, cost = RefineryCost).copy(isRefinery = true),
      building(pylonKind, "Pylon", footprint = 2, cost = PylonCost)
        .copy(constructionStyle = ConstructionStyle.BuilderLeaves),
    ),
    StaticMap.open(MapSize, MapSize),
  )

  private val GeyserId: EntityId = EntityId(1)
  private val PatchId: EntityId = EntityId(2)
  private val BaseId: EntityId = EntityId(3)
  private val WorkerId: EntityId = EntityId(4)
  private val HelperId: EntityId = EntityId(5)
  private val EnemyWorkerId: EntityId = EntityId(6)
  private val SiteId: EntityId = EntityId(7)
  private val FarAnchor: TileCoord = TileCoord(20, 20)
  private val GeyserAnchor: TileCoord = TileCoord(3, 9)

  /** A geyser, a mineral patch, a base and two workers of player 1 near (12, 14), and a worker of player 2. */
  private def start(minerals: Int): GameState =
    def spawn(owner: PlayerId, kind: UnitKindId, x: Int, y: Int): PlayerCommand =
      PlayerCommand(Tick.Zero, owner, CommandPayload.SpawnUnit(kind, Vec2.fromInts(x, y)))
    end spawn
    def node(kind: ResourceKind, x: Int, y: Int): PlayerCommand =
      PlayerCommand(
        Tick.Zero,
        PlayerId.Neutral,
        CommandPayload.SpawnResourceNode(kind, Vec2.fromInts(x, y), 1000),
      )
    end node
    val initial: GameState =
      GameState.initial(Seed, Vector(PlayerState(player1, minerals, 0, 0, 20, 0), PlayerState(player2, 0, 0, 0, 20, 0)))
    val spawns: Vector[PlayerCommand] = Vector(
      node(ResourceKind.Gas, 4, 10),
      node(ResourceKind.Minerals, 4, 18),
      spawn(player1, baseKind, 12, 10),
      spawn(player1, workerKind, 12, 14),
      spawn(player1, workerKind, 14, 14),
      spawn(player2, workerKind, 28, 28),
    )
    Simulation.step(initial, spawns, rules)._1
  end start

  private def issue(state: GameState, payloads: CommandPayload*): (GameState, Vector[GameEvent]) =
    Simulation.step(state, payloads.toVector.map(PlayerCommand(state.tick, player1, _)), rules)
  end issue

  private def after(state: GameState, ticks: Int): GameState =
    Simulation.runScript(state, rules, Map.empty, ticks.toLong)._1
  end after

  private def place(
    kind: UnitKindId = depotKind,
    anchor: TileCoord = FarAnchor,
    worker: EntityId = WorkerId,
    queued: Boolean = false,
  ): CommandPayload =
    CommandPayload.PlaceBuilding(worker, kind, anchor, queued)
  end place

  private def order(order: UnitOrder, worker: EntityId = WorkerId, queued: Boolean = false): CommandPayload =
    CommandPayload.IssueOrder(Vector(worker), order, queued)
  end order

  private def move(x: Int, y: Int): UnitOrder = UnitOrder.MoveTo(Vec2.fromInts(x, y))

  private def minerals(state: GameState): Int = state.playerOf(player1).get.minerals

  private def ordersOf(state: GameState, id: EntityId): Vector[UnitOrder] = state.orders(id.value).orders

  private def ticksLeft(state: GameState): Int = state.underConstruction(SiteId.value).ticksRemaining

  /** A Supply Depot (id 7) that the worker is building. */
  private def depotSite(startMinerals: Int = DepotCost): GameState =
    val site: GameState = after(issue(start(startMinerals), place())._1, WalkTicks)
    assert(site.isConstructing(WorkerId), s"Worker did not start: ${ordersOf(site, WorkerId)}")
    site
  end depotSite

  test("a building is paid for with the command but only starts when the worker gets there"):
    val (ordered, events) = issue(start(DepotCost), place())
    assertEquals(minerals(ordered), 0)
    assertEquals(ordersOf(ordered, WorkerId), Vector(UnitOrder.Build(depotKind, FarAnchor)))
    assert(!events.exists(_.tag == GameEvent.BuildingStartedTag))
    assert(ordered.underConstruction.isEmpty && ordered.dynamicBlocked == start(0).dynamicBlocked)

    val (arrived, walkEvents) = Simulation.runScript(ordered, rules, Map.empty, WalkTicks)
    assert(walkEvents.contains(GameEvent.BuildingStarted(SiteId, depotKind, player1, FarAnchor)))
    assertEquals(minerals(arrived), 0)
    assertEquals(ordersOf(arrived, WorkerId), Vector(UnitOrder.Construct(SiteId)))

    val done: GameState = after(arrived, BuildTicks)
    assert(done.hasCompletedBuilding(player1, depotKind))
    assertEquals(ordersOf(done, WorkerId), Vector.empty)
    assertEquals(minerals(done), 0)

  test("without enough money the command is refused and the worker keeps its orders"):
    val (walking, _) = issue(start(DepotCost - 1), order(move(20, 14)))
    val (refused, events) = issue(walking, place())
    assert(events.contains(GameEvent.InsufficientResources(player1, ResourceKind.Minerals)))
    assertEquals(minerals(refused), DepotCost - 1)
    assertEquals(ordersOf(refused, WorkerId), Vector(move(20, 14)))

  test("a worker that does something else instead gives the full price back"):
    val walking: GameState = after(issue(start(DepotCost), place())._1, 5)
    assertEquals(minerals(walking), 0)
    val loaded: GameState = walking.copy(cargo = IntMap(WorkerId.value -> Cargo(ResourceKind.Minerals, 5)))
    val alternatives: Vector[(String, GameState, CommandPayload)] = Vector(
      ("move", walking, order(move(20, 14))),
      ("stop", walking, CommandPayload.StopUnits(Vector(WorkerId))),
      ("gather", walking, order(UnitOrder.Gather(PatchId))),
      ("return cargo", loaded, CommandPayload.ReturnCargo(Vector(WorkerId))),
    )
    alternatives.foreach: (name, state, payload) =>
      val (redirected, _) = issue(state, payload)
      assertEquals(minerals(redirected), DepotCost, name)
      assert(!ordersOf(redirected, WorkerId).exists(_.tag == UnitOrder.BuildTag), name)
      assert(after(redirected, WalkTicks).underConstruction.isEmpty, name)

  test("the price comes back when the worker dies on the way"):
    val walking: GameState = after(issue(start(DepotCost), place())._1, 5)
    val (killed, _) = issue(walking, CommandPayload.DebugDealDamage(WorkerId, Fixed.fromInt(100)))
    assert(killed.entityOf(WorkerId).isEmpty)
    assertEquals(minerals(killed), DepotCost)

  test("the price comes back when the spot is taken by the time the worker arrives"):
    val (ordered, _) = issue(start(DepotCost), place())
    val rival: WorldDelta = WorldDelta.SpawnEntity(depotKind, player2, Vec2.fromInts(21, 21))
    val (taken, _) = Reducer.applyDeltas(ordered, Vector(rival), rules)
    val (end, events) = Simulation.runScript(taken, rules, Map.empty, WalkTicks)
    val blocked: Vector[GameEvent] = events.filter(_.tag == GameEvent.PlacementBlockedTag)
    assertEquals(blocked, Vector(GameEvent.PlacementBlocked(player1, FarAnchor, refused = false)))
    assertEquals(minerals(end), DepotCost)
    assertEquals(ordersOf(end, WorkerId), Vector.empty)

  // A cliff at x = 16 with a gap that a 2x2 building at `GapAnchor` closes. `FarAnchor` is on the other side.
  private val GapAnchor: TileCoord = TileCoord(16, 20)
  private val GapCenter: Vec2 = Vec2.fromInts(17, 21)

  private def cliffRules(hasGap: Boolean): GameRules =
    val map: StaticMap = StaticMap.fromBuilder(MapSize, MapSize): (x, y) =>
      val isGap: Boolean = hasGap && y >= GapAnchor.y && y < GapAnchor.y + 2
      if x == GapAnchor.x && !isGap then Tile.wallAt(0) else Tile.openAt(0)
    rules.copy(map = map)
  end cliffRules

  private def withDepot(state: GameState, owner: PlayerId, at: Vec2, in: GameRules): GameState =
    Reducer.applyDeltas(state, Vector(WorldDelta.SpawnEntity(depotKind, owner, at)), in)._1
  end withDepot

  private def issueIn(in: GameRules, state: GameState, payload: CommandPayload): (GameState, Vector[GameEvent]) =
    Simulation.step(state, Vector(PlayerCommand(state.tick, player1, payload)), in)
  end issueIn

  private val Unreachable: GameEvent = GameEvent.SiteUnreachable(player1, FarAnchor, refused = true)

  test("a building site without a way to it is refused, and nothing is paid"):
    val closed: GameRules = cliffRules(hasGap = false)
    val open: GameRules = cliffRules(hasGap = true)
    val gapClosed: GameState = withDepot(start(DepotCost), player1, GapCenter, open)
    val walled: GameState = Simulation.step(gapClosed, Vector.empty, open)._1
    Vector((closed, start(DepotCost)), (open, walled)).foreach: (in, state) =>
      val (walking, _) = issueIn(in, state, order(move(10, 20)))
      val (refused, events) = issueIn(in, walking, place())
      assert(events.contains(Unreachable))
      assertEquals(minerals(refused), DepotCost)
      assertEquals(ordersOf(refused, WorkerId), Vector(move(10, 20)))
    assertEquals(minerals(issueIn(open, start(DepotCost), place())._1), 0)

  test("the way to a queued building starts where the orders before it end"):
    val closed: GameRules = cliffRules(hasGap = false)
    val (moving, _) = issueIn(closed, start(DepotCost), order(move(24, 20)))
    val (queued, _) = issueIn(closed, moving, place(queued = true))
    assertEquals(ordersOf(queued, WorkerId).size, 2)
    val (_, events) = issueIn(closed, moving, place(anchor = TileCoord(8, 20), queued = true))
    assert(events.contains(GameEvent.SiteUnreachable(player1, TileCoord(8, 20), refused = true)))

  test("a hidden building on the spot does not refuse the command, and the worker ends up idle with a refund"):
    val hidden: GameState = withDepot(start(DepotCost), player2, Vec2.fromInts(21, 21), rules)
    val depot: UnitSpec = rules.specOf(depotKind).get
    assert(!Placement.canPlace(hidden, rules.map, depot, FarAnchor))
    assert(PlayerKnowledge.canPlace(hidden, rules.map, depot, FarAnchor, player1), "Hidden building was revealed")
    val (ordered, _) = issue(hidden, place())
    assertEquals(minerals(ordered), 0)
    val (end, events) = Simulation.runScript(ordered, rules, Map.empty, WalkTicks)
    assert(events.contains(GameEvent.PlacementBlocked(player1, FarAnchor, refused = false)))
    assertEquals(minerals(end), DepotCost)
    assertEquals(ordersOf(end, WorkerId), Vector.empty)
    // Now that the worker sees the building, the same command is refused.
    assert(issue(end, place())._2.contains(GameEvent.PlacementBlocked(player1, FarAnchor, refused = true)))

  test("a hidden building in the way is only discovered when the worker sees it"):
    val open: GameRules = cliffRules(hasGap = true)
    val hidden: GameState = withDepot(start(DepotCost), player2, GapCenter, open)
    // Far from the gap, so that it starts out of sight.
    val worker: EntityBase = hidden.entities(WorkerId.value)
    val away: EntityBase = worker.copy(transform = worker.transform.copy(position = Vec2.fromInts(4, 4)))
    val blind: GameState = Simulation
      .step(
        hidden.copy(entities = (hidden.entities - HelperId.value).updated(WorkerId.value, away)),
        Vector.empty,
        open,
      )
      ._1
    assert(!blind.fogOfWar(player1.value).isPositionVisible(GapCenter), "The gap is in sight from the start")
    val (ordered, orderEvents) = issueIn(open, blind, place())
    assert(!orderEvents.contains(Unreachable), "The refusal reveals the building")
    assertEquals(minerals(ordered), 0)

    val states: Vector[GameState] =
      Vector.iterate(ordered, 300)(state => Simulation.step(state, Vector.empty, open)._1)
    val gaveUp: Int = states.indexWhere(state => ordersOf(state, WorkerId).isEmpty)
    assert(gaveUp > 0, "The worker never gave up")
    assert(states(gaveUp).fogOfWar(player1.value).isPositionVisible(GapCenter), "Gave up before seeing why")
    assertEquals(minerals(states.last), DepotCost)
    assertEquals(ordersOf(states.last, WorkerId), Vector.empty)

  test("a worker gives up as soon as the way is closed while it walks, and goes on to its queued orders"):
    val open: GameRules = cliffRules(hasGap = true)
    val (ordered, _) = issueIn(open, start(DepotCost), place())
    val (queued, _) = issueIn(open, ordered, order(move(4, 4), queued = true))
    val closed: GameState = withDepot(queued, player1, GapCenter, open)
    val (end, events) = Simulation.step(closed, Vector.empty, open)
    assertEquals(
      events.filter(_.tag == GameEvent.SiteUnreachableTag),
      Vector(GameEvent.SiteUnreachable(player1, FarAnchor, refused = false)),
    )
    assertEquals(minerals(end), DepotCost)
    assertEquals(ordersOf(end, WorkerId), Vector(move(4, 4)))

  test("a worker gives up when its site is built over and closed in while it walks"):
    val (ordered, _) = issue(start(DepotCost), place())
    // Depots on the site and all around it. The flow field then leads to the nearest free tile, away from the site.
    val rivals: Vector[WorldDelta] =
      for
        x <- Vector(19, 21, 23)
        y <- Vector(19, 21, 23)
      yield WorldDelta.SpawnEntity(depotKind, player1, Vec2.fromInts(x, y))
    val (closed, _) = Reducer.applyDeltas(ordered, rivals, rules)
    val (end, events) = Simulation.runScript(closed, rules, Map.empty, WalkTicks)
    val blocked: Vector[GameEvent] = events.filter(_.tag == GameEvent.PlacementBlockedTag)
    assertEquals(blocked, Vector(GameEvent.PlacementBlocked(player1, FarAnchor, refused = false)))
    assertEquals(minerals(end), DepotCost)
    assertEquals(ordersOf(end, WorkerId), Vector.empty)

  test("a paused building without a way to it cannot be resumed"):
    val (halted, _) = issue(depotSite(), CommandPayload.HaltConstruction(Vector(WorkerId)))
    val resume: CommandPayload = order(UnitOrder.Construct(SiteId), worker = HelperId)
    val (_, events) = issueIn(cliffRules(hasGap = false), after(halted, 1), resume)
    assert(events.contains(Unreachable))

  test("the money of a replaced building can be spent on the new one, and repeating a command costs nothing extra"):
    val (ordered, _) = issue(start(DepotCost), place())
    val (moved, _) = issue(ordered, place(anchor = TileCoord(20, 14)))
    assertEquals(minerals(moved), 0)
    assertEquals(ordersOf(moved, WorkerId), Vector(UnitOrder.Build(depotKind, TileCoord(20, 14))))

    val (repeated, _) = issue(start(3 * DepotCost), place(), place(), place())
    assertEquals(minerals(repeated), 2 * DepotCost)
    assertEquals(ordersOf(repeated, WorkerId).size, 1)

    // The refund is available to another worker within the same tick.
    val (switched, _) = issue(ordered, order(move(20, 14)), place(worker = HelperId))
    assertEquals(minerals(switched), 0)
    assertEquals(ordersOf(switched, HelperId), Vector(UnitOrder.Build(depotKind, FarAnchor)))

  test("a Build order that was never paid for is rejected, so it cannot be refunded"):
    val initial: GameState = start(0)
    val (after1, events) = issue(initial, order(UnitOrder.Build(depotKind, FarAnchor)))
    assertEquals(events.count(_.tag == GameEvent.CommandRejectedTag), 1)
    assertEquals(ordersOf(after1, WorkerId), Vector.empty)
    val (after2, _) = issue(after1, CommandPayload.StopUnits(Vector(WorkerId)))
    assertEquals(minerals(after2), 0)

  test("queued buildings are each paid for up front, built in turn, and refunded if the queue is dropped"):
    val second: TileCoord = TileCoord(20, 14)
    val (ordered, _) =
      issue(start(2 * DepotCost), place(), place(anchor = second, queued = true), order(move(14, 20), queued = true))
    assertEquals(minerals(ordered), 0)
    assertEquals(ordersOf(ordered, WorkerId).map(_.tag), Vector(5, 5, 1))

    val (_, repeatEvents) = issue(ordered, place(anchor = second, queued = true))
    assert(repeatEvents.contains(GameEvent.PlacementBlocked(player1, second, refused = true)))

    val (end, events) = Simulation.runScript(ordered, rules, Map.empty, 3L * WalkTicks + 2L * BuildTicks)
    assertEquals(events.count(_.tag == GameEvent.BuildingCompletedTag), 2)
    val pos: Vec2 = end.entities(WorkerId.value).transform.position
    assert(pos.distanceSquaredTo(Vec2.fromInts(14, 20)) <= Fixed.One, s"Did not move on: $pos")

    val building: GameState = after(ordered, WalkTicks)
    assert(building.isConstructing(WorkerId))
    val (halted, _) = issue(building, CommandPayload.HaltConstruction(Vector(WorkerId)))
    assertEquals(minerals(halted), DepotCost)

  test("a builder ignores ordinary orders until it is halted"):
    val site: GameState = depotSite()
    val ignored: Vector[CommandPayload] = Vector(
      order(move(4, 4)),
      order(UnitOrder.Gather(PatchId)),
      order(UnitOrder.HoldPosition),
      CommandPayload.StopUnits(Vector(WorkerId)),
      CommandPayload.ReturnCargo(Vector(WorkerId)),
    )
    ignored.foreach: payload =>
      val (next, _) = issue(site, payload)
      assert(next.isConstructing(WorkerId), s"Distracted by $payload")
      assert(!next.harvesters.contains(WorkerId.value), s"Distracted by $payload")

    val halt: CommandPayload = CommandPayload.HaltConstruction(Vector(WorkerId))
    val (freed, _) = issue(site, halt, order(move(4, 4)))
    assertEquals(ordersOf(freed, WorkerId), Vector(move(4, 4)))

  test("a halted building keeps its progress until another worker resumes it"):
    val site: GameState = after(depotSite(), 5)
    val (halted, _) = issue(site, CommandPayload.HaltConstruction(Vector(WorkerId)))
    val paused: GameState = after(halted, 40)
    assertEquals(ticksLeft(paused), ticksLeft(halted))
    assert(paused.isPausedConstruction(player1, SiteId))
    assertEquals(ordersOf(paused, WorkerId), Vector.empty)

    val (resumed, _) = issue(paused, order(UnitOrder.Construct(SiteId), worker = HelperId))
    val end: GameState = after(resumed, WalkTicks + BuildTicks)
    assert(end.hasCompletedBuilding(player1, depotKind))
    assertEquals(minerals(end), 0)

  test("a building is paused when its builder dies"):
    val (killed, _) = issue(depotSite(), CommandPayload.DebugDealDamage(WorkerId, Fixed.fromInt(100)))
    val paused: GameState = after(killed, 2)
    assert(paused.isPausedConstruction(player1, SiteId))
    assertEquals(ticksLeft(after(paused, 30)), ticksLeft(paused))
    assertEquals(minerals(paused), 0)

  test("only one worker works on a building, and only on paused buildings of its own player"):
    val site: GameState = depotSite()
    val resume: UnitOrder = UnitOrder.Construct(SiteId)
    val (_, busyEvents) = issue(site, order(resume, worker = HelperId))
    assertEquals(busyEvents.count(_.tag == GameEvent.CommandRejectedTag), 1)

    val paused: GameState = after(issue(site, CommandPayload.HaltConstruction(Vector(WorkerId)))._1, 1)
    val enemyOrder: CommandPayload = CommandPayload.IssueOrder(Vector(EnemyWorkerId), resume, queued = false)
    val (_, enemyEvents) = Simulation.step(paused, Vector(PlayerCommand(paused.tick, player2, enemyOrder)), rules)
    assertEquals(enemyEvents.count(_.tag == GameEvent.CommandRejectedTag), 1)

    val both: CommandPayload = CommandPayload.IssueOrder(Vector(WorkerId, HelperId), resume, queued = false)
    val (sent, _) = issue(paused, both)
    val shared: GameState = after(sent, 20)
    assertEquals(shared.underConstruction(SiteId.value).builderId, Some(WorkerId))
    assertEquals(ordersOf(shared, HelperId), Vector.empty)
    assertEquals(ticksLeft(paused) - ticksLeft(shared), 21, "Two workers must not build faster than one")

  test("with BuilderLeaves the worker is free at once and the building finishes by itself"):
    val (ordered, _) =
      issue(start(PylonCost), place(kind = pylonKind), order(move(14, 20), queued = true))
    val placed: GameState = after(ordered, WalkTicks)
    assert(placed.underConstruction.contains(SiteId.value))
    assert(!placed.isConstructing(WorkerId) && !placed.isPausedConstruction(player1, SiteId))
    assert(!ordersOf(placed, WorkerId).exists(_.tag == UnitOrder.ConstructTag))

    val (killed, _) = issue(placed, CommandPayload.DebugDealDamage(WorkerId, Fixed.fromInt(100)))
    assert(after(killed, BuildTicks).hasCompletedBuilding(player1, pylonKind))
    assertEquals(minerals(killed), 0)

  test("the builder of a refinery starts harvesting gas from it, unless it has queued orders"):
    val (ordered, _) = issue(start(RefineryCost), place(kind = refineryKind, anchor = GeyserAnchor))
    val (end, events) = Simulation.runScript(ordered, rules, Map.empty, WalkTicks + BuildTicks + 200L)
    assert(events.contains(GameEvent.BuildingCompleted(SiteId, refineryKind, player1)))
    assert(events.contains(GameEvent.ResourcesDeposited(player1, ResourceKind.Gas, 5)))
    assertEquals(end.harvesters(WorkerId.value).resourceId, GeyserId)

    val (withQueue, _) = issue(ordered, order(UnitOrder.Gather(PatchId), queued = true))
    val mining: GameState = after(withQueue, WalkTicks + BuildTicks + 20)
    assert(mining.hasCompletedBuilding(player1, refineryKind))
    assertEquals(mining.harvesters(WorkerId.value).resourceId, PatchId)

  test("a harvesting worker stops harvesting to build, and keeps its cargo"):
    val initial: GameState = start(DepotCost).copy(cargo = IntMap(WorkerId.value -> Cargo(ResourceKind.Gas, 5)))
    val (harvesting, _) = issue(initial, order(UnitOrder.Gather(PatchId)))
    Vector(false, true).foreach: queued =>
      val (ordered, _) = issue(harvesting, place(queued = queued))
      assert(!ordered.harvesters.contains(WorkerId.value))
      val done: GameState = after(ordered, WalkTicks + BuildTicks)
      assert(done.hasCompletedBuilding(player1, depotKind))
      assertEquals(done.cargo.get(WorkerId.value), Some(Cargo(ResourceKind.Gas, 5)))

  test("cancelling a building frees its builder for its next orders"):
    val (queued, _) = issue(depotSite(), order(move(14, 20), queued = true))
    val (cancelled, _) = issue(queued, CommandPayload.CancelConstruction(SiteId))
    assertEquals(minerals(cancelled), DepotCost * 80 / 100)
    assertEquals(ordersOf(after(cancelled, 1), WorkerId), Vector(move(14, 20)))

  test("a builder keeps working from any side, also between other buildings and at the edge of the map"):
    val anchors: Vector[TileCoord] = Vector(FarAnchor, TileCoord(0, 0), TileCoord(MapSize - 2, 14), TileCoord(16, 8))
    val starts: Vector[Vec2] = Vector((18, 21), (24, 21), (21, 17), (21, 25), (21, 21)).map(Vec2.fromInts(_, _))
    for
      anchor <- anchors
      from <- starts
    do
      // Neighbors on both sides leave the builder no way around the building.
      val neighbors: Vector[WorldDelta] =
        Vector(-2, 2).map(dy => Vec2.fromInts(anchor.x + 1, anchor.y + 1 + dy)).collect:
          case at if at.y.toDouble > 0.0 => WorldDelta.SpawnEntity(depotKind, player2, at)
      val initial: GameState = Reducer.applyDeltas(start(DepotCost), neighbors, rules)._1
      val worker: EntityBase = initial.entities(WorkerId.value)
      val moved: EntityBase = worker.copy(transform = worker.transform.copy(position = from))
      val (ordered, _) =
        issue(initial.copy(entities = initial.entities.updated(WorkerId.value, moved)), place(anchor = anchor))
      val states: Vector[GameState] =
        Vector.iterate(ordered, 400)(state => Simulation.step(state, Vector.empty, rules)._1)
      val working: Vector[GameState] = states.filter(_.isConstructing(WorkerId))
      assertEquals(working.size, BuildTicks, s"Interrupted or never started at $anchor from $from")
      assert(
        working.map(_.entities(WorkerId.value).transform.position).distinct.size > 1,
        s"Builder never moved at $anchor from $from",
      )

  test("StateHash and rulesHash cover construction"):
    val site: GameState = depotSite()
    val other: GameState =
      site.copy(orders = site.orders.updated(WorkerId.value, OrderQueue(Vector(UnitOrder.Construct(EntityId(99))))))
    assertNotEquals(StateHash.compute(other), StateHash.compute(site))
    val pylon: UnitSpec = rules.specOf(pylonKind).get
    val changed: GameRules = rules.copy(unitSpecs =
      rules.unitSpecs.updated(pylonKind.value, pylon.copy(constructionStyle = ConstructionStyle.BuilderStays)),
    )
    assertNotEquals(StateHash.rulesHash(changed), StateHash.rulesHash(rules))

  test("construction replays to a bit-identical state and event stream"):
    val initial: GameState = start(DepotCost + RefineryCost + PylonCost)
    def at(offset: Long, payload: CommandPayload): (Tick, Vector[PlayerCommand]) =
      val tick: Tick = Tick(initial.tick.value + offset)
      tick -> Vector(PlayerCommand(tick, player1, payload))
    end at
    // The pylon is closer to its worker, so it is started first.
    val depotId: EntityId = EntityId(SiteId.value + 1)
    val script: Map[Tick, Vector[PlayerCommand]] = Map(
      at(0L, place()),
      at(1L, place(kind = pylonKind, anchor = TileCoord(20, 14), worker = HelperId)),
      at(2L, place(kind = refineryKind, anchor = GeyserAnchor, worker = HelperId, queued = true)),
      at(90L, CommandPayload.HaltConstruction(Vector(WorkerId))),
      at(100L, order(UnitOrder.Construct(depotId))),
    )
    val (stateA, eventsA) = Simulation.runScript(initial, rules, script, 500L)
    val (stateB, eventsB) = Simulation.runScript(initial, rules, script, 500L)
    assertEquals(eventsA.count(_.tag == GameEvent.BuildingCompletedTag), 3)
    assertEquals(stateA, stateB)
    assertEquals(StateHash.compute(stateA), StateHash.compute(stateB))
    assertEquals(eventsA, eventsB)

end ConstructionSuite
