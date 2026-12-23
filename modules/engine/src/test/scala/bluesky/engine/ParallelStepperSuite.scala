package bluesky.engine

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.*
import bluesky.core.sim.*
import bluesky.core.world.{ StaticMap, Tile }
import cats.effect.IO
import munit.CatsEffectSuite

final class ParallelStepperSuite extends CatsEffectSuite:

  private inline val Seed = 2026L
  private inline val MapSize = 32
  private inline val WallX = 16
  private inline val GapY = 24
  private inline val UnitsPerGroup = 60
  private inline val TotalTicks = 60L
  private inline val TestShardSize = 16
  private inline val UnitSpeed = 4
  private inline val UnitHp = 50

  private val player1: PlayerId = PlayerId(1)
  private val player2: PlayerId = PlayerId(2)
  private val marineKind: UnitKindId = UnitKindId(1)

  private val walledMap: StaticMap =
    StaticMap.fromBuilder(MapSize, MapSize): (x, y) =>
      if x == WallX && y != GapY then Tile.Wall else Tile.Open

  private val rules: GameRules = GameRules.fromSpecs(
    specs = Seq(
      UnitSpec(
        kind = marineKind,
        name = "Marine",
        maxHp = Fixed.fromInt(UnitHp),
        moveSpeed = Fixed.fromInt(UnitSpeed),
        radius = Fixed.fromRatio(3L, 8L),
        supplyCost = 1,
        layer = MovementLayer.Ground,
        weapon = Some(WeaponSpec(damage = Fixed.fromInt(6), range = Fixed.fromInt(5), cooldownTicks = 12)),
        sightRange = Fixed.fromInt(8),
      ),
    ),
    map = walledMap,
  )

  private def initialMatch: GameState =
    GameState.initial(
      seed = Seed,
      players = Vector(
        PlayerState(player1, 50, 0, 0, 200, 0),
        PlayerState(player2, 50, 0, 0, 200, 0),
      ),
    )
  end initialMatch

  test("ParallelStepper with multi-core parTraverse matches pure sequential Simulation bit-for-bit"):
    val p1Spawns: Vector[PlayerCommand] = Vector.tabulate(UnitsPerGroup): i =>
      val x: Int = 2 + (i % 6)
      val y: Int = 2 + (i / 6)
      PlayerCommand(Tick.Zero, player1, CommandPayload.SpawnUnit(marineKind, Vec2.fromInts(x, y)))

    val p2Spawns: Vector[PlayerCommand] = Vector.tabulate(UnitsPerGroup): i =>
      val x: Int = 22 + (i % 6)
      val y: Int = 2 + (i / 6)
      PlayerCommand(Tick.Zero, player2, CommandPayload.SpawnUnit(marineKind, Vec2.fromInts(x, y)))

    val p1Ids: Vector[EntityId] = Vector.tabulate(UnitsPerGroup)(i => EntityId(i + 1))
    val p2Ids: Vector[EntityId] = Vector.tabulate(UnitsPerGroup)(i => EntityId(UnitsPerGroup + i + 1))

    val script: Map[Tick, Vector[PlayerCommand]] = Map(
      Tick(0L) -> (p1Spawns ++ p2Spawns),
      Tick(1L) -> Vector(
        PlayerCommand(
          Tick(1L),
          player1,
          CommandPayload.IssueOrder(p1Ids, UnitOrder.MoveTo(Vec2.fromInts(26, 10)), queued = false),
        ),
        PlayerCommand(
          Tick(1L),
          player2,
          CommandPayload.IssueOrder(p2Ids, UnitOrder.MoveTo(Vec2.fromInts(6, 10)), queued = false),
        ),
      ),
    )

    val (expectedState, _) = Simulation.runScript(initialMatch, rules, script, TotalTicks)

    val parallelProgram: IO[GameState] =
      for
        source = ScriptedCommandSource[IO](script)
        engine <- SimulationEngine.createParallel[IO](
          initialState = initialMatch,
          rules = rules,
          commandSource = source,
          shardSize = TestShardSize,
        )
        result <- (1L to TotalTicks).foldLeft(IO.pure(initialMatch))((acc, _) => acc.flatMap(_ => engine.stepOnce))
      yield result

    parallelProgram.map: parallelState =>
      assertEquals(parallelState, expectedState)
      assertEquals(parallelState.entityCount, UnitsPerGroup * 2)

  test("workers that give up on a building site get the same refund and events in both steppers"):
    val workerKind: UnitKindId = UnitKindId(2)
    val depotKind: UnitKindId = UnitKindId(3)
    val worker: UnitSpec = rules.specOf(marineKind).get.copy(kind = workerKind, weapon = None, isWorker = true)
    val depot: UnitSpec = worker.copy(
      kind = depotKind,
      isWorker = false,
      moveSpeed = Fixed.Zero,
      radius = Fixed.One,
      mineralCost = 25,
      buildTicks = 60,
      footprintTiles = 2,
    )
    val buildRules: GameRules = GameRules.fromSpecs(Seq(worker, depot), walledMap)
    val spawns: Vector[PlayerCommand] =
      Vector(4, 8).map: y =>
        PlayerCommand(Tick.Zero, player1, CommandPayload.SpawnUnit(workerKind, Vec2.fromInts(4, y)))
    val spawned: GameState = Simulation.step(initialMatch, spawns, buildRules)._1
    val places: Vector[PlayerCommand] = Vector((1, 4), (2, 8)).map: (id, y) =>
      val place: CommandPayload =
        CommandPayload.PlaceBuilding(EntityId(id), depotKind, TileCoord(22, y), queued = false)
      PlayerCommand(spawned.tick, player1, place)
    val ordered: GameState = Simulation.step(spawned, places, buildRules)._1
    assertEquals(ordered.playerOf(player1).map(_.minerals), Some(0))

    // Closes the gap in the wall.
    val gapDepot: WorldDelta = WorldDelta.SpawnEntity(depotKind, player1, Vec2.fromInts(WallX + 1, GapY + 1))
    val closed: GameState = Reducer.applyDeltas(ordered, Vector(gapDepot), buildRules)._1
    val (expectedState, expectedEvents) = Simulation.step(closed, Vector.empty, buildRules)
    assertEquals(expectedEvents.count(_.tag == GameEvent.SiteUnreachableTag), 2)
    assertEquals(expectedState.playerOf(player1).map(_.minerals), Some(50))

    ParallelStepper[IO](shardSize = 1)
      .step(closed, Vector.empty, buildRules)
      .map: (parallelState, parallelEvents) =>
        assertEquals(parallelState, expectedState)
        assertEquals(parallelEvents, expectedEvents)

  test("both steppers remember enemy buildings the same way when they are lost from sight, destroyed and seen again"):
    val scoutId: EntityId = EntityId(1)
    val depotId: EntityId = EntityId(3)
    val depotKind: UnitKindId = UnitKindId(3)
    val marine: UnitSpec = rules.specOf(marineKind).get
    val depot: UnitSpec =
      marine.copy(kind = depotKind, weapon = None, moveSpeed = Fixed.Zero, radius = Fixed.One, footprintTiles = 2)
    val scoutRules: GameRules = GameRules.fromSpecs(Seq(marine.copy(weapon = None), depot), StaticMap.open(48, 48))
    def spawn(owner: PlayerId, kind: UnitKindId, x: Int, y: Int): PlayerCommand =
      PlayerCommand(Tick.Zero, owner, CommandPayload.SpawnUnit(kind, Vec2.fromInts(x, y)))
    end spawn
    def moveScout(tick: Long, x: Int): (Tick, Vector[PlayerCommand]) =
      val order: UnitOrder = UnitOrder.MoveTo(Vec2.fromInts(x, 10))
      Tick(tick) -> Vector(
        PlayerCommand(Tick(tick), player1, CommandPayload.IssueOrder(Vector(scoutId), order, queued = false)),
      )
    end moveScout
    val kill: CommandPayload = CommandPayload.DebugDealDamage(depotId, Fixed.fromInt(UnitHp))
    val script: Map[Tick, Vector[PlayerCommand]] = Map(
      Tick(0L) -> Vector(
        spawn(player1, marineKind, 14, 10),
        spawn(player1, depotKind, 4, 4),
        spawn(player2, depotKind, 20, 10),
        spawn(player2, depotKind, 44, 44),
      ),
      moveScout(1L, 4),
      Tick(80L) -> Vector(PlayerCommand(Tick(80L), player1, kill)),
      moveScout(100L, 14),
    )
    def remembered(state: GameState): Set[Int] = state.rememberedBuildings(player1.value).keySet

    val stepper: ParallelStepper[IO] = ParallelStepper[IO](shardSize = 1)
    val run: IO[(GameState, GameState, Vector[Set[Int]])] =
      (0L until 180L).foldLeft(IO.pure((initialMatch, initialMatch, Vector.empty[Set[Int]]))): (acc, tick) =>
        for
          previous <- acc
          (sequential, parallel, memories) = previous
          commands: Vector[PlayerCommand] = script.getOrElse(Tick(tick), Vector.empty)
          (expected, expectedEvents) = Simulation.step(sequential, commands, scoutRules)
          result <- stepper.step(parallel, commands, scoutRules)
          (actual, events) = result
        yield
          assertEquals(actual, expected)
          assertEquals(events, expectedEvents)
          (expected, actual, memories :+ remembered(expected))
    run.map: (end, _, memories) =>
      assert(end.entityOf(depotId).isEmpty)
      assertEquals(memories.slice(80, 100).distinct, Vector(Set(depotId.value)))
      assertEquals(memories.last, Set.empty[Int])

end ParallelStepperSuite
