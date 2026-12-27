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
  private inline val DefenseMapSize = 64
  private inline val DefenseBarracksBuildTicks = 40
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

  private val defenseRules: GameRules =
    val specs: Vector[UnitSpec] = rules.unitSpecs.values.toVector.map: spec =>
      if spec.kind == barracksKind then spec.copy(buildTicks = DefenseBarracksBuildTicks)
      else spec
    GameRules.fromSpecs(specs, StaticMap.open(DefenseMapSize, DefenseMapSize))

  private def defenseConfig(player: PlayerId): BotConfig =
    BotConfig(
      playerId = player,
      attackTargetFallback = Vec2.fromInts(60, 60),
      targetWorkers = 0,
      attackWaveSize = Int.MaxValue,
    )
  end defenseConfig

  private def attackMoveOrders(decisions: Vector[PlayerCommand]): Vector[(Vector[EntityId], Vec2)] =
    decisions.collect:
      case PlayerCommand(_, _, CommandPayload.IssueOrder(ids, UnitOrder.AttackMove(target), false)) =>
        (ids, target)
  end attackMoveOrders

  test("SkirmishBot.decide attacks an enemy beside the Barracks even when more than 12 tiles from the Command Base"):
    val enemyPos: Vec2 = Vec2.fromInts(24, 6)
    val spawns: Vector[PlayerCommand] = Vector(
      PlayerCommand(Tick.Zero, player1, CommandPayload.SpawnUnit(marineKind, enemyPos)),
      PlayerCommand(Tick.Zero, player2, CommandPayload.SpawnUnit(baseKind, Vec2.fromInts(6, 6))),
      PlayerCommand(
        Tick.Zero,
        player2,
        CommandPayload.SpawnUnit(barracksKind, Vec2(Fixed.fromRatio(41L, 2L), Fixed.fromRatio(13L, 2L))),
      ),
      PlayerCommand(Tick.Zero, player2, CommandPayload.SpawnUnit(marineKind, Vec2.fromInts(10, 10))),
      PlayerCommand(Tick.Zero, player2, CommandPayload.SpawnUnit(marineKind, Vec2.fromInts(12, 10))),
    )
    val (state, _) = Simulation.step(freshMatch, spawns, defenseRules)
    val view: GameState = FogView.forPlayer(state, player2)
    val decisions: Vector[PlayerCommand] = SkirmishBot.decide(view, defenseConfig(player2), defenseRules)

    assertEquals(attackMoveOrders(decisions), Vector((Vector(EntityId(4), EntityId(5)), enemyPos)))

  test("SkirmishBot.decide defends enemies just inside 16 tiles and ignores enemies just outside 16 tiles"):
    def runAt(enemyPos: Vec2): (GameState, Vector[PlayerCommand]) =
      val spawns: Vector[PlayerCommand] = Vector(
        PlayerCommand(Tick.Zero, player1, CommandPayload.SpawnUnit(marineKind, enemyPos)),
        PlayerCommand(Tick.Zero, player2, CommandPayload.SpawnUnit(baseKind, Vec2.fromInts(10, 10))),
        PlayerCommand(Tick.Zero, player2, CommandPayload.SpawnUnit(marineKind, Vec2.fromInts(10, 15))),
        PlayerCommand(Tick.Zero, player2, CommandPayload.SpawnUnit(workerKind, Vec2.fromInts(24, 10))),
      )
      val (state, _) = Simulation.step(freshMatch, spawns, defenseRules)
      val view: GameState = FogView.forPlayer(state, player2)
      (view, SkirmishBot.decide(view, defenseConfig(player2), defenseRules))
    end runAt

    val insidePos: Vec2 = Vec2.fromInts(26, 10)
    val outsidePos: Vec2 = Vec2(Fixed.fromInt(26) + Fixed.fromRatio(1L, 16L), Fixed.fromInt(10))
    val (insideView, insideDecisions) = runAt(insidePos)
    val (outsideView, outsideDecisions) = runAt(outsidePos)

    assert(insideView.entities.values.exists(_.owner == player1))
    assertEquals(attackMoveOrders(insideDecisions), Vector((Vector(EntityId(3)), insidePos)))
    assert(outsideView.entities.values.exists(_.owner == player1))
    assertEquals(attackMoveOrders(outsideDecisions), Vector.empty)

  test("SkirmishBot.decide ignores a visible enemy far away from all own buildings"):
    val spawns: Vector[PlayerCommand] = Vector(
      PlayerCommand(Tick.Zero, player1, CommandPayload.SpawnUnit(marineKind, Vec2.fromInts(50, 10))),
      PlayerCommand(Tick.Zero, player2, CommandPayload.SpawnUnit(baseKind, Vec2.fromInts(10, 10))),
      PlayerCommand(Tick.Zero, player2, CommandPayload.SpawnUnit(marineKind, Vec2.fromInts(10, 15))),
      PlayerCommand(Tick.Zero, player2, CommandPayload.SpawnUnit(workerKind, Vec2.fromInts(48, 10))),
    )
    val (state, _) = Simulation.step(freshMatch, spawns, defenseRules)
    val view: GameState = FogView.forPlayer(state, player2)
    val decisions: Vector[PlayerCommand] = SkirmishBot.decide(view, defenseConfig(player2), defenseRules)

    assert(view.entities.values.exists(_.owner == player1))
    assertEquals(attackMoveOrders(decisions), Vector.empty)

  test("SkirmishBot.decide picks the threat nearest to any own building and breaks ties by EntityId"):
    val nearBasePos: Vec2 = Vec2.fromInts(16, 10)
    val nearBarracksPos: Vec2 = Vec2.fromInts(28, 10)
    val spawns: Vector[PlayerCommand] = Vector(
      PlayerCommand(Tick.Zero, player1, CommandPayload.SpawnUnit(marineKind, nearBasePos)),
      PlayerCommand(Tick.Zero, player1, CommandPayload.SpawnUnit(marineKind, nearBarracksPos)),
      PlayerCommand(Tick.Zero, player2, CommandPayload.SpawnUnit(baseKind, Vec2.fromInts(10, 10))),
      PlayerCommand(
        Tick.Zero,
        player2,
        CommandPayload.SpawnUnit(barracksKind, Vec2(Fixed.fromRatio(49L, 2L), Fixed.fromRatio(21L, 2L))),
      ),
      PlayerCommand(Tick.Zero, player2, CommandPayload.SpawnUnit(marineKind, Vec2.fromInts(15, 15))),
    )
    val (state, _) = Simulation.step(freshMatch, spawns, defenseRules)
    val decisions: Vector[PlayerCommand] =
      SkirmishBot.decide(FogView.forPlayer(state, player2), defenseConfig(player2), defenseRules)
    assertEquals(attackMoveOrders(decisions), Vector((Vector(EntityId(5)), nearBarracksPos)))

    val firstTiePos: Vec2 = Vec2.fromInts(15, 20)
    val secondTiePos: Vec2 = Vec2.fromInts(25, 20)
    val tieSpawns: Vector[PlayerCommand] = Vector(
      PlayerCommand(Tick.Zero, player1, CommandPayload.SpawnUnit(marineKind, firstTiePos)),
      PlayerCommand(Tick.Zero, player1, CommandPayload.SpawnUnit(marineKind, secondTiePos)),
      PlayerCommand(Tick.Zero, player2, CommandPayload.SpawnUnit(baseKind, Vec2.fromInts(20, 20))),
      PlayerCommand(Tick.Zero, player2, CommandPayload.SpawnUnit(marineKind, Vec2.fromInts(20, 25))),
    )
    val (tieState, _) = Simulation.step(freshMatch, tieSpawns, defenseRules)
    val tieDecisions: Vector[PlayerCommand] =
      SkirmishBot.decide(FogView.forPlayer(tieState, player2), defenseConfig(player2), defenseRules)
    assertEquals(attackMoveOrders(tieDecisions), Vector((Vector(EntityId(4)), firstTiePos)))

  test("SkirmishBot.decide does not react to an enemy hidden by fog of war"):
    val spawns: Vector[PlayerCommand] = Vector(
      PlayerCommand(Tick.Zero, player1, CommandPayload.SpawnUnit(marineKind, Vec2.fromInts(22, 10))),
      PlayerCommand(Tick.Zero, player2, CommandPayload.SpawnUnit(baseKind, Vec2.fromInts(10, 10))),
      PlayerCommand(Tick.Zero, player2, CommandPayload.SpawnUnit(marineKind, Vec2.fromInts(6, 10))),
    )
    val (state, _) = Simulation.step(freshMatch, spawns, defenseRules)
    val view: GameState = FogView.forPlayer(state, player2)
    val decisions: Vector[PlayerCommand] = SkirmishBot.decide(view, defenseConfig(player2), defenseRules)

    assert(!view.entities.values.exists(_.owner == player1))
    assertEquals(attackMoveOrders(decisions), Vector.empty)

  test("SkirmishBot.decide gives defense orders only to idle combat units, not workers or busy units"):
    val enemyPos: Vec2 = Vec2.fromInts(15, 10)
    val spawns: Vector[PlayerCommand] = Vector(
      PlayerCommand(Tick.Zero, player1, CommandPayload.SpawnUnit(marineKind, enemyPos)),
      PlayerCommand(Tick.Zero, player2, CommandPayload.SpawnUnit(baseKind, Vec2.fromInts(10, 10))),
      PlayerCommand(Tick.Zero, player2, CommandPayload.SpawnUnit(workerKind, Vec2.fromInts(6, 10))),
      PlayerCommand(Tick.Zero, player2, CommandPayload.SpawnUnit(marineKind, Vec2.fromInts(6, 14))),
      PlayerCommand(Tick.Zero, player2, CommandPayload.SpawnUnit(marineKind, Vec2.fromInts(10, 15))),
    )
    val (spawned, _) = Simulation.step(freshMatch, spawns, defenseRules)
    val busyMarineId: EntityId = EntityId(4)
    val idleMarineId: EntityId = EntityId(5)
    val giveMove: Vector[PlayerCommand] = Vector(
      PlayerCommand(
        spawned.tick,
        player2,
        CommandPayload.IssueOrder(Vector(busyMarineId), UnitOrder.MoveTo(Vec2.fromInts(6, 30)), queued = false),
      ),
    )
    val (state, _) = Simulation.step(spawned, giveMove, defenseRules)
    val decisions: Vector[PlayerCommand] =
      SkirmishBot.decide(FogView.forPlayer(state, player2), defenseConfig(player2), defenseRules)

    assertEquals(attackMoveOrders(decisions), Vector((Vector(idleMarineId), enemyPos)))

  test("SkirmishBot.decide still defends finished and unfinished buildings when its Command Base is gone"):
    val finishedEnemyPos: Vec2 = Vec2.fromInts(25, 10)
    val finishedSpawns: Vector[PlayerCommand] = Vector(
      PlayerCommand(Tick.Zero, player1, CommandPayload.SpawnUnit(marineKind, finishedEnemyPos)),
      PlayerCommand(
        Tick.Zero,
        player2,
        CommandPayload.SpawnUnit(barracksKind, Vec2(Fixed.fromRatio(41L, 2L), Fixed.fromRatio(21L, 2L))),
      ),
      PlayerCommand(Tick.Zero, player2, CommandPayload.SpawnUnit(marineKind, Vec2.fromInts(10, 10))),
    )
    val (finishedState, _) = Simulation.step(freshMatch, finishedSpawns, defenseRules)
    assert(finishedState.dropoffs.get(player2.value).forall(_.isEmpty))
    val finishedDecisions: Vector[PlayerCommand] =
      SkirmishBot.decide(FogView.forPlayer(finishedState, player2), defenseConfig(player2), defenseRules)
    assertEquals(attackMoveOrders(finishedDecisions), Vector((Vector(EntityId(3)), finishedEnemyPos)))

    val unfinishedEnemyPos: Vec2 = Vec2.fromInts(25, 11)
    val (withUnfinished, _) = Reducer.applyDeltas(
      freshMatch,
      Vector(
        WorldDelta.StartBuilding(barracksKind, player2, TileCoord(20, 10), builderId = None),
        WorldDelta.SpawnEntity(marineKind, player2, Vec2.fromInts(10, 10)),
        WorldDelta.SpawnEntity(marineKind, player1, unfinishedEnemyPos),
      ),
      defenseRules,
    )
    val (unfinishedState, _) = Simulation.step(withUnfinished, Vector.empty, defenseRules)
    assert(unfinishedState.underConstruction.contains(EntityId(1).value))
    assert(unfinishedState.dropoffs.get(player2.value).forall(_.isEmpty))
    val unfinishedDecisions: Vector[PlayerCommand] =
      SkirmishBot.decide(FogView.forPlayer(unfinishedState, player2), defenseConfig(player2), defenseRules)
    assertEquals(attackMoveOrders(unfinishedDecisions), Vector((Vector(EntityId(2)), unfinishedEnemyPos)))

  private def rememberedEnemyBaseView: (GameState, EntityId, Vec2, EntityId) =
    val enemyBasePos: Vec2 = Vec2.fromInts(22, 10)
    val enemyBaseId: EntityId = EntityId(1)
    val scoutId: EntityId = EntityId(3)
    val defenderId: EntityId = EntityId(4)
    val spawns: Vector[PlayerCommand] = Vector(
      PlayerCommand(Tick.Zero, player1, CommandPayload.SpawnUnit(baseKind, enemyBasePos)),
      PlayerCommand(Tick.Zero, player2, CommandPayload.SpawnUnit(baseKind, Vec2.fromInts(10, 10))),
      PlayerCommand(Tick.Zero, player2, CommandPayload.SpawnUnit(workerKind, Vec2.fromInts(19, 10))),
      PlayerCommand(Tick.Zero, player2, CommandPayload.SpawnUnit(marineKind, Vec2.fromInts(6, 10))),
    )
    val (seen, _) = Simulation.step(freshMatch, spawns, defenseRules)
    val scout: EntityBase = seen.entities(scoutId.value)
    val home: EntityBase = scout.copy(transform = scout.transform.copy(position = Vec2.fromInts(6, 14)))
    val (fogged, _) =
      Simulation.step(seen.copy(entities = seen.entities.updated(scoutId.value, home)), Vector.empty, defenseRules)
    (FogView.forPlayer(fogged, player2), enemyBaseId, enemyBasePos, defenderId)
  end rememberedEnemyBaseView

  test("SkirmishBot.decide does not send a defense order for a remembered enemy building in fog"):
    val (view, enemyBaseId, enemyBasePos, _) = rememberedEnemyBaseView
    assert(view.entities.contains(enemyBaseId.value))
    assert(view.fogOfWar.get(player2.value).exists(!_.isPositionVisible(enemyBasePos)))

    val decisions: Vector[PlayerCommand] = SkirmishBot.decide(view, defenseConfig(player2), defenseRules)
    assertEquals(attackMoveOrders(decisions), Vector.empty)

  test("SkirmishBot.decide still targets a remembered enemy building in fog when launching an attack wave"):
    val (view, enemyBaseId, enemyBasePos, defenderId) = rememberedEnemyBaseView
    assert(view.entities.contains(enemyBaseId.value))
    assert(view.fogOfWar.get(player2.value).exists(!_.isPositionVisible(enemyBasePos)))

    val cfg: BotConfig = defenseConfig(player2).copy(attackWaveSize = 1)
    val decisions: Vector[PlayerCommand] = SkirmishBot.decide(view, cfg, defenseRules)
    assertEquals(attackMoveOrders(decisions), Vector((Vector(defenderId), enemyBasePos)))

end SkirmishBotSuite
