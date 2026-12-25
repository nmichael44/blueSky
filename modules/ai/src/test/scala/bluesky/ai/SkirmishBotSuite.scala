package bluesky.ai

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.*
import bluesky.core.sim.{ CommandPayload, PlayerCommand, Reducer, Simulation, WorldDelta }
import bluesky.core.world.StaticMap
import bluesky.engine.{ LocalCommandQueue, RecordingCommandSource, ReplayVerifier, SimulationEngine }
import cats.effect.IO
import cats.effect.testkit.TestControl
import cats.syntax.foldable.*
import munit.CatsEffectSuite
import scala.concurrent.duration.DurationLong

final class SkirmishBotSuite extends CatsEffectSuite:

  private inline val Seed = 909L
  private inline val MapSize = 24
  private inline val AiMatchTicks = 80L

  private val player1: PlayerId = PlayerId(1)
  private val player2: PlayerId = PlayerId(2)
  private val workerKind: UnitKindId = UnitKindId(1)
  private val marineKind: UnitKindId = UnitKindId(2)
  private val baseKind: UnitKindId = UnitKindId(10)
  private val barracksKind: UnitKindId = UnitKindId(11)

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
        mineralCost = 50,
        buildTicks = 10,
        isWorker = true,
        sightRange = Fixed.fromInt(6),
      ),
      UnitSpec(
        kind = marineKind,
        name = "Marine",
        maxHp = Fixed.fromInt(45),
        moveSpeed = Fixed.fromInt(4),
        radius = Fixed.fromRatio(3L, 8L),
        supplyCost = 1,
        layer = MovementLayer.Ground,
        mineralCost = 50,
        buildTicks = 10,
        weapon = Some(WeaponSpec(damage = Fixed.fromInt(8), range = Fixed.fromInt(5), cooldownTicks = 10)),
        sightRange = Fixed.fromInt(7),
      ),
      UnitSpec(
        kind = baseKind,
        name = "Base",
        maxHp = Fixed.fromInt(500),
        moveSpeed = Fixed.Zero,
        radius = Fixed.fromInt(2),
        supplyCost = 0,
        layer = MovementLayer.Ground,
        supplyProvided = 20,
        footprintTiles = 4,
        isDropoff = true,
        trainableKinds = Vector(workerKind),
        sightRange = Fixed.fromInt(8),
      ),
      UnitSpec(
        kind = barracksKind,
        name = "Barracks",
        maxHp = Fixed.fromInt(350),
        moveSpeed = Fixed.Zero,
        radius = Fixed.fromRatio(3L, 2L),
        supplyCost = 0,
        layer = MovementLayer.Ground,
        footprintTiles = 3,
        trainableKinds = Vector(marineKind),
        sightRange = Fixed.fromInt(8),
      ),
    ),
    map = StaticMap.open(MapSize, MapSize),
  )

  private def freshMatch: GameState =
    GameState.initial(
      seed = Seed,
      players = Vector(
        PlayerState(player1, 200, 0, 0, 0, 0),
        PlayerState(player2, 200, 0, 0, 0, 0),
      ),
    )
  end freshMatch

  test("FogView hides unseen enemy units and masks opponent buildingCount while preserving own state"):
    val spawns: Vector[PlayerCommand] = Vector(
      PlayerCommand(
        Tick.Zero,
        PlayerId.Neutral,
        CommandPayload.SpawnResourceNode(ResourceKind.Minerals, Vec2.fromInts(2, 2), 1000),
      ),
      PlayerCommand(Tick.Zero, player1, CommandPayload.SpawnUnit(baseKind, Vec2.fromInts(4, 4))),
      PlayerCommand(Tick.Zero, player1, CommandPayload.SpawnUnit(marineKind, Vec2.fromInts(3, 3))),
      PlayerCommand(Tick.Zero, player2, CommandPayload.SpawnUnit(baseKind, Vec2.fromInts(20, 20))),
      PlayerCommand(Tick.Zero, player2, CommandPayload.SpawnUnit(marineKind, Vec2.fromInts(19, 19))),
    )
    val (state, _) = Simulation.step(freshMatch, spawns, rules)
    val p1View: GameState = FogView.forPlayer(state, player1)

    assertEquals(state.entityCount, 5)
    assertEquals(p1View.entityCount, 3) // Mineral + P1 Base + P1 Marine; distant P2 entities hidden!
    assertEquals(p1View.playerOf(player1).map(_.buildingCount), Some(1))
    assertEquals(p1View.playerOf(player2).map(_.buildingCount), Some(0))

  test("FogView does not reveal a refinery the player cannot see"):
    val refinerySpec: UnitSpec = UnitSpec(
      kind = UnitKindId(12),
      name = "Refinery",
      maxHp = Fixed.fromInt(300),
      moveSpeed = Fixed.Zero,
      radius = Fixed.fromRatio(3L, 2L),
      supplyCost = 0,
      layer = MovementLayer.Ground,
      footprintTiles = 3,
      isRefinery = true,
    )
    val withRefinery: GameRules = GameRules.fromSpecs(rules.unitSpecs.values.toVector :+ refinerySpec, rules.map)
    val spawns: Vector[PlayerCommand] = Vector(
      PlayerCommand(
        Tick.Zero,
        PlayerId.Neutral,
        CommandPayload.SpawnResourceNode(ResourceKind.Gas, Vec2.fromInts(20, 20), 1000),
      ),
      PlayerCommand(Tick.Zero, player2, CommandPayload.SpawnUnit(refinerySpec.kind, Vec2.fromInts(20, 20))),
      PlayerCommand(Tick.Zero, player1, CommandPayload.SpawnUnit(baseKind, Vec2.fromInts(4, 4))),
    )
    val (state, _) = Simulation.step(freshMatch, spawns, withRefinery)
    def refineryOnGeyser(view: GameState): Option[EntityId] = view.resources(1).refineryId
    val builtId: EntityId = refineryOnGeyser(state).getOrElse(fail("Expected a refinery on the geyser"))
    assertEquals(state.entityOf(builtId).map(_.owner), Some(player2))
    assertEquals(refineryOnGeyser(FogView.forPlayer(state, player1)), None)
    assertEquals(refineryOnGeyser(FogView.forPlayer(state, player2)), Some(builtId))

  test("FogView shows remembered enemy buildings as last seen and does not reveal what happened to them"):
    val refinerySpec: UnitSpec = rules
      .specOf(barracksKind)
      .get
      .copy(kind = UnitKindId(12), name = "Refinery", trainableKinds = Vector.empty, isRefinery = true)
    val withRefinery: GameRules = GameRules.fromSpecs(rules.unitSpecs.values.toVector :+ refinerySpec, rules.map)
    val scoutId: EntityId = EntityId(2)
    val enemyBaseId: EntityId = EntityId(4)
    val refineryId: EntityId = EntityId(5)
    val spawns: Vector[PlayerCommand] = Vector(
      PlayerCommand(
        Tick.Zero,
        PlayerId.Neutral,
        CommandPayload.SpawnResourceNode(ResourceKind.Gas, Vec2.fromInts(20, 14), 1000),
      ),
      PlayerCommand(Tick.Zero, player1, CommandPayload.SpawnUnit(workerKind, Vec2.fromInts(17, 17))),
      PlayerCommand(Tick.Zero, player2, CommandPayload.SpawnUnit(baseKind, Vec2.fromInts(20, 20))),
      PlayerCommand(Tick.Zero, player2, CommandPayload.SpawnUnit(refinerySpec.kind, Vec2.fromInts(20, 14))),
      PlayerCommand(Tick.Zero, player1, CommandPayload.SpawnUnit(baseKind, Vec2.fromInts(4, 4))),
      PlayerCommand(Tick.Zero, player2, CommandPayload.SpawnUnit(baseKind, Vec2.fromInts(4, 20))),
    )
    def step(state: GameState): GameState = Simulation.step(state, Vector.empty, withRefinery)._1
    val seen: GameState = Simulation.step(freshMatch, spawns, withRefinery)._1
    val scout: EntityBase = seen.entities(scoutId.value)
    val home: EntityBase = scout.copy(transform = scout.transform.copy(position = Vec2.fromInts(8, 4)))
    val standing: GameState = step(seen.copy(entities = seen.entities.updated(scoutId.value, home)))
    val destroyed: Vector[WorldDelta] = Vector(enemyBaseId, refineryId).map(WorldDelta.DestroyEntity(_))
    val gone: GameState = step(Reducer.applyDeltas(standing, destroyed, withRefinery)._1)
    assert(gone.entityOf(enemyBaseId).isEmpty && gone.resources(1).refineryId.isEmpty)

    val before: GameState = FogView.forPlayer(standing, player1)
    val after: GameState = FogView.forPlayer(gone, player1)
    assertEquals(before.entities.keySet, Set(1, 2, 3, 4, 5))
    assertEquals(before.dropoffs(player2.value), Vector(enemyBaseId))
    // The second base of player 2 was never seen, so it is not listed.
    assertEquals(before.buildings(player2.value), Vector(enemyBaseId, refineryId))
    assertEquals(before.resources(1).refineryId, Some(refineryId))
    assertEquals(after.entities, before.entities)
    assertEquals(after.vitals, before.vitals)
    assertEquals(after.dropoffs, before.dropoffs)
    assertEquals(after.buildings, before.buildings)
    assertEquals(after.resources, before.resources)
    assertEquals(after.underConstruction, before.underConstruction)
    assertEquals(after.rememberedBuildings.keySet, Set(player1.value))

  test("SkirmishBot.decide orders idle workers to mine, trains Marines, and launches AttackMove waves"):
    val spawns: Vector[PlayerCommand] = Vector(
      PlayerCommand(
        Tick.Zero,
        PlayerId.Neutral,
        CommandPayload.SpawnResourceNode(ResourceKind.Minerals, Vec2.fromInts(2, 6), 1000),
      ),
      PlayerCommand(Tick.Zero, player2, CommandPayload.SpawnUnit(baseKind, Vec2.fromInts(6, 6))),
      PlayerCommand(Tick.Zero, player2, CommandPayload.SpawnUnit(barracksKind, Vec2.fromInts(11, 6))),
      PlayerCommand(Tick.Zero, player2, CommandPayload.SpawnUnit(workerKind, Vec2.fromInts(4, 6))),
      PlayerCommand(Tick.Zero, player2, CommandPayload.SpawnUnit(marineKind, Vec2.fromInts(10, 10))),
      PlayerCommand(Tick.Zero, player2, CommandPayload.SpawnUnit(marineKind, Vec2.fromInts(11, 10))),
    )
    val (state, _) = Simulation.step(freshMatch, spawns, rules)
    val cfg: BotConfig = BotConfig(player2, Vec2.fromInts(20, 20), targetWorkers = 1, attackWaveSize = 2)
    val decisions: Vector[PlayerCommand] = SkirmishBot.decide(FogView.forPlayer(state, player2), cfg, rules)

    assert(decisions.exists(_.payload match
      case CommandPayload.IssueOrder(_, UnitOrder.Gather(_), _) => true
      case _                                                    => false
    ))
    assert(decisions.exists(_.payload match
      case CommandPayload.TrainUnit(_, kind) => kind == marineKind
      case _                                 => false
    ))
    assert(decisions.exists(_.payload match
      case CommandPayload.IssueOrder(ids, UnitOrder.AttackMove(_), _) => ids.size == 2
      case _                                                          => false
    ))

  test("concurrent AI vs AI fibers with ParallelStepper and RecordingCommandSource replay bit-identically"):
    val initialSpawns: Vector[PlayerCommand] = Vector(
      PlayerCommand(
        Tick.Zero,
        PlayerId.Neutral,
        CommandPayload.SpawnResourceNode(ResourceKind.Minerals, Vec2.fromInts(2, 6), 1500),
      ),
      PlayerCommand(
        Tick.Zero,
        PlayerId.Neutral,
        CommandPayload.SpawnResourceNode(ResourceKind.Minerals, Vec2.fromInts(21, 16), 1500),
      ),
      PlayerCommand(Tick.Zero, player1, CommandPayload.SpawnUnit(baseKind, Vec2.fromInts(6, 6))),
      PlayerCommand(Tick.Zero, player1, CommandPayload.SpawnUnit(barracksKind, Vec2.fromInts(6, 11))),
      PlayerCommand(Tick.Zero, player1, CommandPayload.SpawnUnit(workerKind, Vec2.fromInts(4, 6))),
      PlayerCommand(Tick.Zero, player1, CommandPayload.SpawnUnit(marineKind, Vec2.fromInts(9, 9))),
      PlayerCommand(Tick.Zero, player1, CommandPayload.SpawnUnit(marineKind, Vec2.fromInts(9, 10))),
      PlayerCommand(Tick.Zero, player2, CommandPayload.SpawnUnit(baseKind, Vec2.fromInts(18, 16))),
      PlayerCommand(Tick.Zero, player2, CommandPayload.SpawnUnit(barracksKind, Vec2.fromInts(18, 11))),
      PlayerCommand(Tick.Zero, player2, CommandPayload.SpawnUnit(workerKind, Vec2.fromInts(20, 16))),
      PlayerCommand(Tick.Zero, player2, CommandPayload.SpawnUnit(marineKind, Vec2.fromInts(15, 13))),
      PlayerCommand(Tick.Zero, player2, CommandPayload.SpawnUnit(marineKind, Vec2.fromInts(15, 14))),
    )

    val program: IO[(GameState, bluesky.engine.ReplayLog)] =
      for
        queue <- LocalCommandQueue.create[IO]
        _ <- initialSpawns.traverse_(queue.submit)
        recorder <- RecordingCommandSource.wrap[IO](Seed, queue)
        engine <- SimulationEngine.createParallel[IO](freshMatch, rules, recorder, shardSize = 4)
        bot1 = SkirmishBot[IO](
          BotConfig(player1, Vec2.fromInts(18, 16), attackWaveSize = 2, thinkInterval = 250.millis),
          rules,
          engine,
          queue,
        )
        bot2 = SkirmishBot[IO](
          BotConfig(player2, Vec2.fromInts(6, 6), attackWaveSize = 2, thinkInterval = 250.millis),
          rules,
          engine,
          queue,
        )
        f1 <- bot1.runUntilMatchEnds.start
        f2 <- bot2.runUntilMatchEnds.start
        finalState <- engine.runTicks(AiMatchTicks).guarantee(f1.cancel >> f2.cancel)
        log <- recorder.snapshotLog
      yield (finalState, log)

    TestControl.executeEmbed(program).map: (finalState, log) =>
      assertEquals(finalState.tick, Tick(AiMatchTicks))
      assert(log.commandCount > initialSpawns.size, s"Expected AI bots to submit commands, got ${log.commandCount}")
      assert(ReplayVerifier.verify(freshMatch, rules, log, finalState))

end SkirmishBotSuite
