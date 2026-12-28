package bluesky.engine

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.*
import bluesky.core.sim.*
import bluesky.core.world.{ StaticMap, Tile }
import cats.effect.IO
import cats.syntax.traverse.*
import munit.CatsEffectSuite
import scala.util.Random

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

  test("both steppers agree on every tick while armies discover buildings that go up and down"):
    val depotKind: UnitKindId = UnitKindId(3)
    val depot: UnitSpec =
      rules
        .specOf(marineKind)
        .get
        .copy(kind = depotKind, weapon = None, moveSpeed = Fixed.Zero, radius = Fixed.One, footprintTiles = 2)
    val battleRules: GameRules = GameRules.fromSpecs(rules.unitSpecs.values.toVector :+ depot, walledMap)
    def commandsFor(state: GameState, random: Random): Vector[PlayerCommand] =
      def command(owner: PlayerId, payload: CommandPayload): PlayerCommand = PlayerCommand(state.tick, owner, payload)
      if state.tick == Tick.Zero then
        Vector((player1, depotKind, 2, 30), (player2, depotKind, 30, 2)).map: (owner, kind, x, y) =>
          command(owner, CommandPayload.SpawnUnit(kind, Vec2.fromInts(x, y)))
        ++ Vector.tabulate(2 * UnitsPerGroup): i =>
          val (owner, left) = if i % 2 == 0 then (player1, 2) else (player2, 20)
          command(owner, CommandPayload.SpawnUnit(marineKind, Vec2.fromInts(left + (i / 2) % 10, 4 + i / 20)))
      else if state.tick.value % 5L != 0L then Vector.empty
      else
        val owner: PlayerId = if random.nextBoolean() then player1 else player2
        val units: Vector[EntityId] = state.entities.iterator
          .collect { case (id, base) if base.owner == owner && !base.spec.isBuilding => EntityId(id) }
          .filter(_ => random.nextInt(3) == 0)
          .toVector
        val target: Vec2 = Vec2.fromInts(2 + random.nextInt(MapSize - 4), 2 + random.nextInt(MapSize - 4))
        val order: UnitOrder =
          random.nextInt(3) match
            case 0 => UnitOrder.MoveTo(target)
            case 1 => UnitOrder.AttackMove(target)
            case _ => UnitOrder.Patrol(target, None)
        // The first two entities are the depots that keep the battle going.
        val buildings: Vector[Int] =
          state.entities.iterator.collect { case (id, base) if id > 2 && base.spec.isBuilding => id }.toVector
        val change: Option[CommandPayload] =
          if buildings.nonEmpty && random.nextBoolean() then
            val victim: EntityId = EntityId(buildings(random.nextInt(buildings.size)))
            Some(CommandPayload.DebugDealDamage(victim, Fixed.fromInt(UnitHp)))
          else
            Option.when(Placement.canPlace(state, walledMap, depot, walledMap.worldToTile(target)))(
              CommandPayload.SpawnUnit(depotKind, target + Vec2(Fixed.One, Fixed.One)),
            )
        change.toVector.map(command(owner, _)) :+
          command(owner, CommandPayload.IssueOrder(units, order, queued = random.nextInt(4) == 0))
    end commandsFor

    val stepper: ParallelStepper[IO] = ParallelStepper[IO](shardSize = TestShardSize)
    /** How many buildings, apart from the first two, were discovered by an opponent in the course of the battle. */
    def battle(seed: Long): IO[Int] =
      val random: Random = Random(seed)
      (0 until 200)
        .foldLeft(IO.pure((initialMatch, initialMatch, Set.empty[Int]))): (acc, _) =>
          for
            previous <- acc
            (sequential, parallel, discoveries) = previous
            commands: Vector[PlayerCommand] = commandsFor(sequential, random)
            (expected, expectedEvents) = Simulation.step(sequential, commands, battleRules)
            result <- stepper.step(parallel, commands, battleRules)
          yield
            assertEquals(result._1, expected, s"seed $seed, tick ${sequential.tick.value}")
            assertEquals(result._2, expectedEvents)
            val known: Iterator[Int] = expected.rememberedBuildings.valuesIterator.flatMap(_.keysIterator)
            (expected, result._1, discoveries ++ known.filter(_ > 2))
        .map(_._3.size)
    end battle
    (1L to 4L).toVector
      .traverse(battle)
      .map(discoveries => assert(discoveries.forall(_ >= 3), s"Too little was discovered: $discoveries"))

  test("both steppers agree on every tick while units pass others that hold their position"):
    val tankKind: UnitKindId = UnitKindId(2)
    val marine: UnitSpec = rules.specOf(marineKind).get.copy(weapon = None)
    val tank: UnitSpec = marine.copy(kind = tankKind, radius = Fixed.fromRatio(3L, 4L))
    val passRules: GameRules = GameRules.fromSpecs(Seq(marine, tank), walledMap)
    def commandsFor(state: GameState, random: Random): Vector[PlayerCommand] =
      if state.tick == Tick.Zero then
        Vector.tabulate(80): i =>
          val (owner, left) = if i % 2 == 0 then (player1, 2) else (player2, 19)
          val kind: UnitKindId = if i % 8 < 2 then tankKind else marineKind
          val at: Vec2 = Vec2.fromInts(left + (i / 2) % 10, 4 + 2 * (i / 20))
          PlayerCommand(state.tick, owner, CommandPayload.SpawnUnit(kind, at))
      else if state.tick.value % 5L != 1L then Vector.empty
      else
        Vector(player1, player2).map: owner =>
          val units: Vector[EntityId] = state.entities.iterator
            .collect { case (id, base) if base.owner == owner => EntityId(id) }
            .filter(_ => random.nextInt(3) == 0)
            .toVector
          val target: Vec2 = Vec2.fromInts(2 + random.nextInt(MapSize - 4), 2 + random.nextInt(MapSize - 4))
          val order: UnitOrder =
            random.nextInt(4) match
              case 0 => UnitOrder.HoldPosition
              case 1 => UnitOrder.Patrol(target, None)
              case _ => UnitOrder.MoveTo(target)
          PlayerCommand(state.tick, owner, CommandPayload.IssueOrder(units, order, queued = false))
    end commandsFor

    val stepper: ParallelStepper[IO] = ParallelStepper[IO](shardSize = TestShardSize)
    /** On how many ticks there were routes around holding units, and units that these held up. */
    def battle(seed: Long): IO[(Int, Int)] =
      val random: Random = Random(seed)
      (0 until 200)
        .foldLeft(IO.pure((initialMatch, initialMatch, 0, 0))): (acc, _) =>
          for
            previous <- acc
            (sequential, parallel, around, blocked) = previous
            commands: Vector[PlayerCommand] = commandsFor(sequential, random)
            (expected, expectedEvents) = Simulation.step(sequential, commands, passRules)
            result <- stepper.step(parallel, commands, passRules)
          yield
            assertEquals(result._1, expected, s"seed $seed, tick ${sequential.tick.value}")
            assertEquals(result._2, expectedEvents)
            val hasAround: Boolean = expected.flowFieldCaches.keysIterator.exists(!RouteKey.fromRaw(_).isDirect)
            val hasBlocked: Boolean = expected.orders.valuesIterator.exists(_.blockedTicks > 0)
            (expected, result._1, around + (if hasAround then 1 else 0), blocked + (if hasBlocked then 1 else 0))
        .map((_, _, around, blocked) => (around, blocked))
    end battle
    (1L to 3L).toVector
      .traverse(battle)
      .map: counts =>
        assert(counts.forall((around, blocked) => around >= 100 && blocked >= 10), s"Too little happened: $counts")

end ParallelStepperSuite
