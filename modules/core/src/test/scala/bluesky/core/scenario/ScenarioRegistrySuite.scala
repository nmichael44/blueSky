package bluesky.core.scenario

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.*
import bluesky.core.sim.{
  CommandPayload,
  GameEvent,
  Placement,
  PlayerCommand,
  Reducer,
  Simulation,
  StateHash,
  WorldDelta,
}
import bluesky.core.world.{ FlowField, StaticMap }
import munit.FunSuite

final class ScenarioRegistrySuite extends FunSuite:
  private inline val SampleSeed = 4242L
  private inline val UnknownPlayerRaw = 99
  private inline val MinBaseResourceClearance = 3
  private inline val GeyserHalfTiles = 1
  private inline val BaseFootprint = 4

  test("ScenarioRegistry resolves default EmeraldAtoll, new biome maps, and legacy arenas, rejecting unknown ids"):
    assertEquals(ScenarioRegistry.Default, EmeraldAtoll)
    Vector(EmeraldAtoll, ObsidianCaldera, FrostpeakFjord, Skirmish160x160, Skirmish80x56).foreach: scenario =>
      assertEquals(ScenarioRegistry.find(scenario.id), Some(scenario))
      assert(ScenarioRegistry.availableIds.contains(scenario.id))
    assertEquals(ScenarioRegistry.find("non-existent-map"), None)

  test("EmeraldAtoll, ObsidianCaldera, and FrostpeakFjord have symmetry, valid bases, water, and paths"):
    val organicMaps: Vector[(Scenario, Vector[TileCoord], Vector[TileCoord])] = Vector(
      (EmeraldAtoll, EmeraldAtoll.ExpansionAnchors, EmeraldAtoll.AllBaseAnchors),
      (ObsidianCaldera, ObsidianCaldera.ExpansionAnchors, ObsidianCaldera.AllBaseAnchors),
      (FrostpeakFjord, FrostpeakFjord.ExpansionAnchors, FrostpeakFjord.AllBaseAnchors),
    )
    organicMaps.foreach: (scenario, expansions, allAnchors) =>
      val state1: GameState = scenario.buildInitialState(SampleSeed)
      val state2: GameState = scenario.buildInitialState(SampleSeed)
      assertEquals(state1, state2, s"${scenario.id} must be deterministic")
      assertEquals(StateHash.compute(state1), StateHash.compute(state2))
      assertEquals(scenario.rulesHash, StateHash.rulesHash(scenario.rules))

      val map: StaticMap = scenario.rules.map
      assertEquals(map.width, 160)
      assertEquals(map.height, 160)
      assert(map.hasElevation, s"${scenario.id} must have elevated plateaus")
      assert(map.hasWater, s"${scenario.id} must have water/liquid features")
      assert(scenario.landmarks.nonEmpty, s"${scenario.id} must have scenic landmarks")

      // Exact 180-degree rotational symmetry across all 25,600 tiles
      var y: Int = 0
      while y < map.height do
        var x: Int = 0
        while x < map.width do
          val mx: Int = map.width - 1 - x
          val my: Int = map.height - 1 - y
          assertEquals(
            map.tileAt(x, y),
            map.tileAt(mx, my),
            s"${scenario.id} terrain mismatch at ($x, $y) vs ($mx, $my)",
          )
          x += 1
        y += 1

      // Exact 180-degree symmetry in units and 80 minerals + 20 geysers
      val mapWFixed: Fixed = Fixed.fromInt(map.width)
      val mapHFixed: Fixed = Fixed.fromInt(map.height)
      def mirrored(p: Vec2): Vec2 = Vec2(mapWFixed - p.x, mapHFixed - p.y)
      val p1Units = state1.entities.valuesIterator
        .collect { case b if b.owner == PlayerId(1) => (b.kind, b.transform.position) }
        .toSet
      val p2Units = state1.entities.valuesIterator
        .collect { case b if b.owner == PlayerId(2) => (b.kind, b.transform.position) }
        .toSet
      assertEquals(p1Units.map((k, p) => (k, mirrored(p))), p2Units, s"${scenario.id} unit symmetry failed")

      val resources = state1.resources.iterator
        .map((id, node) => (node.kind, node.remaining, state1.entities(id).transform.position))
        .toSet
      assertEquals(resources.count(_._1 == ResourceKind.Minerals), 80, s"${scenario.id} mineral count")
      assertEquals(resources.count(_._1 == ResourceKind.Gas), 20, s"${scenario.id} geyser count")
      assertEquals(resources.map((k, amt, p) => (k, amt, mirrored(p))), resources, s"${scenario.id} resource symmetry")

      // Every geyser fits a 3x3 Refinery, every expansion fits a 4x4 Command Base, all keep >= 3 tile clearance
      val baseSpec: UnitSpec = scenario.rules.specOf(UnitKinds.CommandBase).get
      val refinerySpec: UnitSpec = scenario.rules.specOf(UnitKinds.Refinery).get
      state1.resources.foreach: (id, node) =>
        if node.kind == ResourceKind.Gas then
          val at: Vec2 = state1.entities(id).transform.position
          val anchor: TileCoord = TileCoord(at.x.floorInt - GeyserHalfTiles, at.y.floorInt - GeyserHalfTiles)
          assert(
            Placement.canPlace(state1, map, refinerySpec, anchor),
            s"${scenario.id}: Refinery blocked at (${at.x.toDouble}, ${at.y.toDouble})",
          )

      assertEquals(expansions.size, 8)
      expansions.foreach: anchor =>
        assert(Placement.canPlace(state1, map, baseSpec, anchor), s"${scenario.id}: Expansion blocked at $anchor")

      allAnchors.foreach: anchor =>
        val bMinX: Int = anchor.x
        val bMaxX: Int = anchor.x + BaseFootprint - 1
        val bMinY: Int = anchor.y
        val bMaxY: Int = anchor.y + BaseFootprint - 1
        state1.resources.foreach: (id, node) =>
          val pos: Vec2 = state1.entities(id).transform.position
          val half: Int = if node.kind == ResourceKind.Gas then GeyserHalfTiles else 0
          val gapX: Int = math.max(bMinX - (pos.x.floorInt + half) - 1, (pos.x.floorInt - half) - bMaxX - 1)
          val gapY: Int = math.max(bMinY - (pos.y.floorInt + half) - 1, (pos.y.floorInt - half) - bMaxY - 1)
          assert(math.max(gapX, gapY) >= MinBaseResourceClearance, s"${scenario.id}: clearance failed at $anchor")

      // Ground pathfinding connects P1 main to P2 main and all 8 expansions (testing static map + buildings)
      val p1Home: TileCoord = map.worldToTile(scenario.homeBaseFor(PlayerId(1)))
      val p2Home: TileCoord = map.worldToTile(scenario.homeBaseFor(PlayerId(2)))
      val p1Goal: TileCoord = TileCoord(p1Home.x + 3, p1Home.y)
      val p2Start: TileCoord = TileCoord(p2Home.x - 3, p2Home.y)
      val field: FlowField = FlowField.compute(map, state1.dynamicBlocked, p1Goal)
      assert(field.isReachable(p2Start), s"${scenario.id}: P2 main must be reachable on foot from P1 main")
      expansions.foreach: anchor =>
        assert(field.isReachable(anchor), s"${scenario.id}: Expansion $anchor must be reachable on foot from P1 main")

      // Every landmark sits on a solid non-water Blocked tile
      scenario.landmarks.foreach: lm =>
        val tile = map.tiles(map.indexOf(lm.tile.x, lm.tile.y))
        assert(!tile.isWalkable && !tile.isWater, s"${scenario.id}: landmark ${lm.tile} must sit on solid Blocked tile")

  test("Skirmish160x160 is deterministic with exact 180-degree rotational symmetry in terrain, units, and resources"):
    val state1: GameState = Skirmish160x160.buildInitialState(SampleSeed)
    val state2: GameState = Skirmish160x160.buildInitialState(SampleSeed)

    assertEquals(state1, state2)
    assertEquals(StateHash.compute(state1), StateHash.compute(state2))
    assertEquals(Skirmish160x160.rulesHash, StateHash.rulesHash(Skirmish160x160.rules))

    val map: StaticMap = Skirmish160x160.rules.map
    assertEquals(map.width, Skirmish160x160.ArenaWidth)
    assertEquals(map.height, Skirmish160x160.ArenaHeight)
    assert(map.hasElevation)
    assertEquals(map.elevationAt(16, 140), 1)
    assertEquals(map.elevationAt(144, 20), 1)
    assertEquals(map.elevationAt(62, 64), 1)
    assertEquals(map.elevationAt(97, 95), 1)
    assertEquals(map.elevationAt(80, 80), 0)

    var y: Int = 0
    while y < map.height do
      var x: Int = 0
      while x < map.width do
        val mx: Int = map.width - 1 - x
        val my: Int = map.height - 1 - y
        assertEquals(map.tileAt(x, y), map.tileAt(mx, my), s"Terrain mismatch at ($x, $y) vs ($mx, $my)")
        x += 1
      y += 1

    val mapWFixed: Fixed = Fixed.fromInt(map.width)
    val mapHFixed: Fixed = Fixed.fromInt(map.height)
    def mirrored(p: Vec2): Vec2 = Vec2(mapWFixed - p.x, mapHFixed - p.y)

    val p1Units: Set[(UnitKindId, Vec2)] = state1.entities.valuesIterator
      .collect { case b if b.owner == Skirmish160x160.Player1 => (b.kind, b.transform.position) }
      .toSet
    val p2Units: Set[(UnitKindId, Vec2)] = state1.entities.valuesIterator
      .collect { case b if b.owner == Skirmish160x160.Player2 => (b.kind, b.transform.position) }
      .toSet
    assert(p1Units.nonEmpty)
    assertEquals(p1Units.map((k, p) => (k, mirrored(p))), p2Units)

    val resources: Set[(ResourceKind, Int, Vec2)] = state1.resources.iterator
      .map((id, node) => (node.kind, node.remaining, state1.entities(id).transform.position))
      .toSet
    assertEquals(resources.count(_._1 == ResourceKind.Minerals), 80)
    assertEquals(resources.count(_._1 == ResourceKind.Gas), 20)
    assertEquals(resources.map((k, amt, p) => (k, amt, mirrored(p))), resources)

  test("Skirmish160x160 expansion bases, refineries, clearances, and cross-map ground paths are valid"):
    val initial: GameState = Skirmish160x160.buildInitialState(SampleSeed)
    val map: StaticMap = Skirmish160x160.rules.map
    val baseSpec: UnitSpec = Skirmish160x160.rules.specOf(UnitKinds.CommandBase).get
    val refinerySpec: UnitSpec = Skirmish160x160.rules.specOf(UnitKinds.Refinery).get

    // Every geyser fits a 3x3 Refinery
    val geysers: Vector[Vec2] = initial.resources.iterator
      .collect { case (id, node) if node.kind == ResourceKind.Gas => initial.entities(id).transform.position }
      .toVector
    assertEquals(geysers.size, 20)
    geysers.foreach: at =>
      val anchor: TileCoord = TileCoord(at.x.floorInt - GeyserHalfTiles, at.y.floorInt - GeyserHalfTiles)
      assert(
        Placement.canPlace(initial, map, refinerySpec, anchor),
        s"Refinery blocked at (${at.x.toDouble}, ${at.y.toDouble})",
      )

    // Every empty expansion fits a 4x4 Command Base
    assertEquals(Skirmish160x160.ExpansionAnchors.size, 8)
    Skirmish160x160.ExpansionAnchors.foreach: anchor =>
      assert(Placement.canPlace(initial, map, baseSpec, anchor), s"Expansion base blocked at $anchor")

    // Every base anchor (both mains + all 8 expansions) keeps >= 3 free tiles clearance from every resource
    Skirmish160x160.AllBaseAnchors.foreach: anchor =>
      val bMinX: Int = anchor.x
      val bMaxX: Int = anchor.x + BaseFootprint - 1
      val bMinY: Int = anchor.y
      val bMaxY: Int = anchor.y + BaseFootprint - 1
      initial.resources.foreach: (id, node) =>
        val pos: Vec2 = initial.entities(id).transform.position
        val half: Int = if node.kind == ResourceKind.Gas then GeyserHalfTiles else 0
        val rMinX: Int = pos.x.floorInt - half
        val rMaxX: Int = pos.x.floorInt + half
        val rMinY: Int = pos.y.floorInt - half
        val rMaxY: Int = pos.y.floorInt + half
        val gapX: Int = math.max(bMinX - rMaxX - 1, rMinX - bMaxX - 1)
        val gapY: Int = math.max(bMinY - rMaxY - 1, rMinY - bMaxY - 1)
        val chebyshevGap: Int = math.max(gapX, gapY)
        assert(
          chebyshevGap >= MinBaseResourceClearance,
          s"Base $anchor too close (gap=$chebyshevGap) to ${node.kind} at (${pos.x.toDouble}, ${pos.y.toDouble})",
        )

    // Ground pathfinding connects P1 main to P2 main and every expansion base
    val p1MainGoal: TileCoord = TileCoord(18, 140)
    val field: FlowField = FlowField.compute(map, initial.dynamicBlocked, p1MainGoal)
    assert(field.isReachable(TileCoord(140, 20)), "P2 main must be reachable on foot from P1 main")
    Skirmish160x160.ExpansionAnchors.foreach: anchor =>
      assert(field.isReachable(anchor), s"Expansion $anchor must be reachable on foot from P1 main")

  test("Skirmish160x160 workers fan out across minerals and both players mine equally"):
    val initial: GameState = Skirmish160x160.buildInitialState(SampleSeed)
    val (afterFanOut, _) = Simulation.runScript(initial, Skirmish160x160.rules, Map.empty, 60L)
    Vector(Skirmish160x160.Player1, Skirmish160x160.Player2).foreach: player =>
      val distinctTargets: Int = afterFanOut.entities.iterator
        .collect:
          case (id, base) if base.owner == player && base.spec.isWorker =>
            afterFanOut.harvesters(id).resourceId
        .toSet
        .size
      assert(distinctTargets >= 4, s"Player ${player.value} workers did not fan out: $distinctTargets patches")

    val (afterOpening, openingEvents) = Simulation.runScript(initial, Skirmish160x160.rules, Map.empty, 2400L)
    val (_, steadyEvents) = Simulation.runScript(afterOpening, Skirmish160x160.rules, Map.empty, 2400L)
    def mined(events: Vector[GameEvent], player: PlayerId): Int =
      events
        .collect { case GameEvent.ResourcesDeposited(owner, _, amount) if owner == player => amount }
        .sum
    end mined
    val p1Opening: Int = mined(openingEvents, Skirmish160x160.Player1)
    val p2Opening: Int = mined(openingEvents, Skirmish160x160.Player2)
    val p1Steady: Int = mined(steadyEvents, Skirmish160x160.Player1)
    val p2Steady: Int = mined(steadyEvents, Skirmish160x160.Player2)
    assert(p1Opening > 0 && math.abs(p1Opening - p2Opening) * 40 <= p1Opening, s"2m: P1=$p1Opening, P2=$p2Opening")
    assert(p1Steady > 0 && math.abs(p1Steady - p2Steady) * 100 <= p1Steady, s"steady: P1=$p1Steady, P2=$p2Steady")

  test("Skirmish80x56.buildInitialState is deterministic and symmetric across both players"):
    val state1: GameState = Skirmish80x56.buildInitialState(SampleSeed)
    val state2: GameState = Skirmish80x56.buildInitialState(SampleSeed)

    assertEquals(state1, state2)
    assertEquals(StateHash.compute(state1), StateHash.compute(state2))
    assertEquals(Skirmish80x56.rulesHash, StateHash.rulesHash(Skirmish80x56.rules))

    val map: StaticMap = Skirmish80x56.rules.map
    assertEquals(map.width, Skirmish80x56.ArenaWidth)
    assertEquals(map.height, Skirmish80x56.ArenaHeight)
    var y: Int = 0
    while y < map.height do
      var x: Int = 0
      while x < map.width do
        val mx: Int = map.width - 1 - x
        assertEquals(map.tileAt(x, y), map.tileAt(mx, y), s"Terrain mismatch at ($x, $y) vs ($mx, $y)")
        x += 1
      y += 1

    val mapWFixed: Fixed = Fixed.fromInt(map.width)
    def mirrored(p: Vec2): Vec2 = Vec2(mapWFixed - p.x, p.y)

    val p1Entities: Vector[(UnitKindId, Vec2)] = state1.entities.valuesIterator
      .collect { case b if b.owner == Skirmish80x56.Player1 => (b.kind, b.transform.position) }
      .toVector
    val p2Entities: Vector[(UnitKindId, Vec2)] = state1.entities.valuesIterator
      .collect { case b if b.owner == Skirmish80x56.Player2 => (b.kind, b.transform.position) }
      .toVector
    assert(p1Entities.nonEmpty)
    assertEquals(p1Entities.size, p2Entities.size)
    assertEquals(p1Entities.toSet.size, p1Entities.size)
    assertEquals(p1Entities.map((k, p) => (k, mirrored(p))).toSet, p2Entities.toSet)

    val resources: Vector[(ResourceKind, Int, Vec2)] = state1.resources.iterator
      .map((id, node) => (node.kind, node.remaining, state1.entities(id).transform.position))
      .toVector
    assertEquals(resources.count(_._1 == ResourceKind.Minerals), 30)
    assertEquals(resources.count(_._1 == ResourceKind.Gas), 8)
    assertEquals(resources.toSet.size, resources.size)
    assertEquals(resources.map((k, amt, p) => (k, amt, mirrored(p))).toSet, resources.toSet)

    assertEquals(
      state1.playerOf(Skirmish80x56.Player1).map(_.minerals),
      state1.playerOf(Skirmish80x56.Player2).map(_.minerals),
    )
    assertEquals(
      state1.playerOf(Skirmish80x56.Player1).map(_.supplyUsed),
      state1.playerOf(Skirmish80x56.Player2).map(_.supplyUsed),
    )
    assert(!state1.spatialGrid.isEmpty)
    assert(state1.fogOfWar.contains(Skirmish80x56.Player1.value))
    assert(state1.fogOfWar.contains(Skirmish80x56.Player2.value))
    assert(map.hasElevation)
    assertEquals(map.elevationAt(10, 28), 1)
    assertEquals(map.elevationAt(70, 28), 1)
    assertEquals(map.elevationAt(40, 28), 0)

  test("homeBaseFor returns player base anchor and falls back to map center for unknown player"):
    val p1Home: Vec2 = Skirmish80x56.homeBaseFor(Skirmish80x56.Player1)
    val p2Home: Vec2 = Skirmish80x56.homeBaseFor(Skirmish80x56.Player2)
    val fallback: Vec2 = Skirmish80x56.homeBaseFor(PlayerId(UnknownPlayerRaw))

    assertEquals(p1Home, Vec2.fromInts(10, 28))
    assertEquals(p2Home, Vec2.fromInts(70, 28))
    assertEquals(fallback, Vec2.fromInts(Skirmish80x56.ArenaWidth / 2, Skirmish80x56.ArenaHeight / 2))

  test("Skirmish80x56 workers start on the middle mineral patch and fan out from there"):
    val initial: GameState = Skirmish80x56.buildInitialState(SampleSeed)
    val p1Middle: Vec2 = Vec2(Fixed.fromInt(4) + Fixed.Half, Fixed.fromInt(28) + Fixed.Half)
    val p2Middle: Vec2 = Vec2(Fixed.fromInt(75) + Fixed.Half, Fixed.fromInt(28) + Fixed.Half)
    Vector((Skirmish80x56.Player1, p1Middle), (Skirmish80x56.Player2, p2Middle)).foreach: (player, middlePatch) =>
      def targets(state: GameState): Vector[Vec2] =
        state.entities.iterator
          .collect:
            case (id, base) if base.owner == player && base.spec.isWorker =>
              state.entities(state.harvesters(id).resourceId.value).transform.position
          .toVector
      end targets

      assertEquals(targets(initial), Vector.fill(4)(middlePatch))
      val (later, _) = Simulation.runScript(initial, Skirmish80x56.rules, Map.empty, 40L)
      assert(targets(later).distinct.size > 1, s"Workers did not fan out: ${targets(later)}")

  test("both Skirmish80x56 players mine about the same amount, although their minerals are on opposite sides"):
    val initial: GameState = Skirmish80x56.buildInitialState(SampleSeed)
    val (_, events) = Simulation.runScript(initial, Skirmish80x56.rules, Map.empty, 2400L)
    def mined(player: PlayerId): Int =
      events
        .collect { case GameEvent.ResourcesDeposited(owner, _, amount) if owner == player => amount }
        .sum
    end mined
    val west: Int = mined(Skirmish80x56.Player1)
    val east: Int = mined(Skirmish80x56.Player2)
    assert(west > 0 && math.abs(west - east) * 100 <= west, s"Player 1 mined $west, player 2 mined $east")

  test("a refinery fits on every Skirmish80x56 geyser"):
    val initial: GameState = Skirmish80x56.buildInitialState(SampleSeed)
    val refinery: UnitSpec = Skirmish80x56.rules.specOf(UnitKinds.Refinery).get
    val geysers: Vector[Vec2] = initial.resources.iterator
      .collect { case (id, node) if node.kind == ResourceKind.Gas => initial.entities(id).transform.position }
      .toVector
    assertEquals(geysers.size, 8)
    geysers.foreach: at =>
      val anchor: TileCoord = TileCoord(at.x.floorInt - 1, at.y.floorInt - 1)
      assert(
        Placement.canPlace(initial, Skirmish80x56.rules.map, refinery, anchor),
        s"No room at (${at.x.toDouble}, ${at.y.toDouble})",
      )

  Vector(
    (Skirmish160x160, Skirmish160x160.Player1, 20),
    (Skirmish80x56, Skirmish80x56.Player1, 15),
  ).foreach: (scenario, player, minThirdWorkerGainPct) =>
    test(s"${scenario.id} gas geyser saturates optimally at 3 workers"):
      val basePos: Vec2 = scenario.homeBaseFor(player)
      val initial: GameState = scenario.buildInitialState(SampleSeed)
      val (geyserId, geyserPos) = initial.resources.iterator
        .collect:
          case (id, node) if node.kind == ResourceKind.Gas =>
            (EntityId(id), initial.entities(id).transform.position)
        .minBy((_, pos) => pos.distanceSquaredTo(basePos))

      def gasIncome(workerCount: Int): Int =
        val (withRefinery, _) = Reducer.applyDeltas(
          initial,
          Vector(WorldDelta.SpawnEntity(UnitKinds.Refinery, player, geyserPos)),
          scenario.rules,
        )
        val workers: Vector[EntityId] = withRefinery.entities.iterator
          .collect { case (id, b) if b.owner == player && b.spec.isWorker => EntityId(id) }
          .toVector
        val gather: PlayerCommand = PlayerCommand(
          withRefinery.tick,
          player,
          CommandPayload.IssueOrder(workers.take(workerCount), UnitOrder.Gather(geyserId), queued = false),
        )
        val (ordered, _) = Simulation.step(withRefinery, Vector(gather), scenario.rules)
        // Warm up into steady state, then measure 60 seconds (1200 ticks) of gas deposits
        val (warmed, _) = Simulation.runScript(ordered, scenario.rules, Map.empty, 400L)
        val (_, events) = Simulation.runScript(warmed, scenario.rules, Map.empty, 1200L)
        events
          .collect { case GameEvent.ResourcesDeposited(owner, ResourceKind.Gas, amt) if owner == player => amt }
          .sum
      end gasIncome

      val g1: Int = gasIncome(1)
      val g2: Int = gasIncome(2)
      val g3: Int = gasIncome(3)
      val g4: Int = gasIncome(4)
      assert(g2 > g1, s"Expected 2 workers ($g2) > 1 worker ($g1)")
      assert(
        (g3 - g2) * 100 >= g2 * minThirdWorkerGainPct,
        s"Expected 3rd worker to add >= $minThirdWorkerGainPct% gas: g1=$g1, g2=$g2, g3=$g3, g4=$g4",
      )
      assert(
        g4 <= g3 + 8,
        s"Expected 3 workers to saturate the geyser (4th adds no throughput): g1=$g1, g2=$g2, g3=$g3, g4=$g4",
      )

  Vector(
    (Skirmish160x160, Skirmish160x160.Player1, 8),
    (Skirmish80x56, Skirmish80x56.Player1, 5),
  ).foreach: (scenario, player, patchCount) =>
    test(s"${scenario.id} mineral line saturates close to 2 workers per patch"):
      val basePos: Vec2 = scenario.homeBaseFor(player)
      val initial: GameState = scenario.buildInitialState(SampleSeed)
      val nearestPatch: EntityId = initial.resources.iterator
        .collect { case (id, node) if node.kind == ResourceKind.Minerals => EntityId(id) }
        .minBy(id => initial.entities(id.value).transform.position.distanceSquaredTo(basePos))

      def mineralIncome(workersPerPatch: Int): Int =
        val targetCount: Int = patchCount * workersPerPatch
        val existing: Vector[EntityId] = initial.entities.iterator
          .collect { case (id, b) if b.owner == player && b.spec.isWorker => EntityId(id) }
          .toVector
        val extraNeeded: Int = math.max(0, targetCount - existing.size)
        val extraSpawns: Vector[WorldDelta] = Vector.tabulate(extraNeeded): i =>
          val offset: Vec2 = Vec2(Fixed.fromInt(i % 4 - 2), Fixed.fromInt(i / 4 + 3))
          WorldDelta.SpawnEntity(UnitKinds.Worker, player, basePos + offset)
        val (withWorkers, _) = Reducer.applyDeltas(initial, extraSpawns, scenario.rules)
        val workers: Vector[EntityId] = withWorkers.entities.iterator
          .collect { case (id, b) if b.owner == player && b.spec.isWorker => EntityId(id) }
          .take(targetCount)
          .toVector
        val gather: PlayerCommand = PlayerCommand(
          withWorkers.tick,
          player,
          CommandPayload.IssueOrder(workers, UnitOrder.Gather(nearestPatch), queued = false),
        )
        val (ordered, _) = Simulation.step(withWorkers, Vector(gather), scenario.rules)
        val (warmed, _) = Simulation.runScript(ordered, scenario.rules, Map.empty, 400L)
        val (_, events) = Simulation.runScript(warmed, scenario.rules, Map.empty, 1200L)
        events
          .collect { case GameEvent.ResourcesDeposited(owner, ResourceKind.Minerals, amt) if owner == player => amt }
          .sum
      end mineralIncome

      val m1: Int = mineralIncome(1)
      val m2: Int = mineralIncome(2)
      val m3: Int = mineralIncome(3)
      assert(m2 * 100 >= m1 * 160, s"Expected 2/patch ($m2) to greatly beat 1/patch ($m1)")
      assert(
        m2 * 100 >= m3 * 95,
        s"Expected 2/patch ($m2) to be >= 95% of 3/patch ($m3): m1=$m1, m2=$m2, m3=$m3",
      )

  test("scenario landmarks are symmetric and never overlap"):
    assertEquals(ObsidianCaldera.landmarks.size, 4)
    ScenarioRegistry.All.foreach: scenario =>
      val marks: Vector[MapLandmark] = scenario.landmarks
      marks.combinations(2).foreach: pair =>
        val a: TileCoord = pair(0).tile
        val b: TileCoord = pair(1).tile
        val distSq: Int = (a.x - b.x) * (a.x - b.x) + (a.y - b.y) * (a.y - b.y)
        assert(distSq >= 9, s"${scenario.id}: overlapping landmarks at $a and $b")

  test("every walkable tile on every scenario is reachable on foot from a main base (no sealed pockets)"):
    ScenarioRegistry.All.foreach: scenario =>
      val map: StaticMap = scenario.rules.map
      val p1Main: TileCoord = map.worldToTile(scenario.homeBaseFor(PlayerId(1)))
      val field: FlowField = FlowField.compute(map, scala.collection.immutable.BitSet.empty, p1Main)
      var unreachable: Int = 0
      var firstUnreachable: TileCoord = TileCoord(0, 0)
      var y: Int = 0
      while y < map.height do
        var x: Int = 0
        while x < map.width do
          val coord: TileCoord = TileCoord(x, y)
          if map.isWalkable(coord) && !field.isReachable(coord) then
            if unreachable == 0 then firstUnreachable = coord
            unreachable += 1
          x += 1
        y += 1
      assertEquals(
        unreachable,
        0,
        s"${scenario.id}: found $unreachable sealed walkable tiles (first at $firstUnreachable)",
      )

  test("StandardUnits build times follow unit, building, and producer-vs-unit ordering"):
    val byKind: Map[UnitKindId, UnitSpec] = StandardUnits.Specs.map(spec => spec.kind -> spec).toMap
    def ticksOf(kind: UnitKindId): Int =
      byKind.getOrElse(kind, fail(s"Missing spec for $kind")).buildTicks
    end ticksOf

    StandardUnits.Specs.foreach: spec =>
      assert(spec.buildTicks > 0, s"${spec.name} buildTicks must be positive, got ${spec.buildTicks}")

    val workerTicks: Int = ticksOf(UnitKinds.Worker)
    val marineTicks: Int = ticksOf(UnitKinds.Marine)
    val scoutTicks: Int = ticksOf(UnitKinds.Scout)
    val tankTicks: Int = ticksOf(UnitKinds.ArtilleryTank)
    assert(
      workerTicks < marineTicks && marineTicks < scoutTicks && scoutTicks < tankTicks,
      s"Expected Worker ($workerTicks) < Marine ($marineTicks) < Scout ($scoutTicks) < Tank ($tankTicks)",
    )

    val depotTicks: Int = ticksOf(UnitKinds.SupplyDepot)
    val refineryTicks: Int = ticksOf(UnitKinds.Refinery)
    val barracksTicks: Int = ticksOf(UnitKinds.Barracks)
    val factoryTicks: Int = ticksOf(UnitKinds.Factory)
    val baseTicks: Int = ticksOf(UnitKinds.CommandBase)
    assert(
      depotTicks < refineryTicks && refineryTicks < barracksTicks && barracksTicks < factoryTicks &&
        factoryTicks < baseTicks,
      s"Expected Depot ($depotTicks) < Refinery ($refineryTicks) < Barracks ($barracksTicks) < " +
        s"Factory ($factoryTicks) < Command Base ($baseTicks)",
    )

    StandardUnits.Specs.foreach: building =>
      building.trainableKinds.headOption.foreach: firstUnitKind =>
        val firstUnitTicks: Int = ticksOf(firstUnitKind)
        assert(
          building.buildTicks > firstUnitTicks,
          s"${building.name} (${building.buildTicks}) must take longer than its first unit " +
            s"${byKind(firstUnitKind).name} ($firstUnitTicks)",
        )

end ScenarioRegistrySuite
