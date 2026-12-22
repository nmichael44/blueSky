package bluesky.core.sim

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.*
import bluesky.core.world.{ StaticMap, Tile, VisionGrid }
import munit.FunSuite

final class CombatAndVisionSuite extends FunSuite:

  private inline val Seed = 555L
  private inline val MapSize = 24
  private inline val DuelHp = 10
  private inline val MarineDamage = 10
  private inline val TankHp = 150
  private inline val TankDamage = 25
  private inline val TankSplashRadius = 2
  private inline val TankProjectileSpeed = 10
  private inline val CooldownTicks = 10
  private inline val SightTiles = 6

  private val player1: PlayerId = PlayerId(1)
  private val player2: PlayerId = PlayerId(2)
  private val duelistKind: UnitKindId = UnitKindId(1)
  private val tankKind: UnitKindId = UnitKindId(2)
  private val targetKind: UnitKindId = UnitKindId(3)
  private val outpostKind: UnitKindId = UnitKindId(4)

  private val rules: GameRules = GameRules.fromSpecs(
    specs = Seq(
      UnitSpec(
        kind = duelistKind,
        name = "Duelist",
        maxHp = Fixed.fromInt(DuelHp),
        moveSpeed = Fixed.fromInt(4),
        radius = Fixed.fromRatio(3L, 8L),
        supplyCost = 1,
        layer = MovementLayer.Ground,
        weapon = Some(
          WeaponSpec(damage = Fixed.fromInt(MarineDamage), range = Fixed.fromInt(5), cooldownTicks = CooldownTicks),
        ),
        sightRange = Fixed.fromInt(SightTiles),
      ),
      UnitSpec(
        kind = tankKind,
        name = "Tank",
        maxHp = Fixed.fromInt(TankHp),
        moveSpeed = Fixed.fromInt(3),
        radius = Fixed.fromRatio(3L, 4L),
        supplyCost = 3,
        layer = MovementLayer.Ground,
        weapon = Some(
          WeaponSpec(
            damage = Fixed.fromInt(TankDamage),
            range = Fixed.fromInt(8),
            cooldownTicks = 30,
            projectileSpeed = Fixed.fromInt(TankProjectileSpeed),
            splashRadius = Fixed.fromInt(TankSplashRadius),
            acquisitionRange = Fixed.fromInt(9),
          ),
        ),
        sightRange = Fixed.fromInt(8),
      ),
      UnitSpec(
        kind = targetKind,
        name = "Dummy",
        maxHp = Fixed.fromInt(20),
        moveSpeed = Fixed.Zero,
        radius = Fixed.fromRatio(3L, 8L),
        supplyCost = 1,
        layer = MovementLayer.Ground,
        sightRange = Fixed.fromInt(4),
      ),
      UnitSpec(
        kind = outpostKind,
        name = "Outpost",
        maxHp = Fixed.fromInt(20),
        moveSpeed = Fixed.Zero,
        radius = Fixed.One,
        supplyCost = 0,
        footprintTiles = 2,
        layer = MovementLayer.Ground,
        sightRange = Fixed.fromInt(4),
      ),
    ),
    map = StaticMap.open(MapSize, MapSize),
  )

  private def freshMatch: GameState =
    GameState.initial(
      seed = Seed,
      players = Vector(
        PlayerState(player1, 50, 0, 0, 50, 0),
        PlayerState(player2, 50, 0, 0, 50, 0),
      ),
    )
  end freshMatch

  test("simultaneous lethal attacks trade kills fairly with zero ID-order bias"):
    val script: Map[Tick, Vector[PlayerCommand]] = Map(
      Tick(0L) -> Vector(
        PlayerCommand(Tick(0L), player1, CommandPayload.SpawnUnit(duelistKind, Vec2.fromInts(10, 10))),
        PlayerCommand(Tick(0L), player2, CommandPayload.SpawnUnit(duelistKind, Vec2.fromInts(13, 10))),
      ),
    )
    // Tick 0 spawns + builds spatialGrid; Tick 1 both duelists auto-acquire and fire simultaneously
    val (finalState, events) = Simulation.runScript(freshMatch, rules, script, 2L)
    assertEquals(finalState.entityCount, 0)
    val firedCount: Int = events.count:
      case GameEvent.WeaponFired(_, _, _, _) => true
      case _                                 => false
    assertEquals(firedCount, 2)

  test("artillery projectile deals AoE splash damage to clustered enemies and triggers victory"):
    val script: Map[Tick, Vector[PlayerCommand]] = Map(
      Tick(0L) -> Vector(
        PlayerCommand(Tick(0L), player1, CommandPayload.SpawnUnit(outpostKind, Vec2.fromInts(2, 2))),
        PlayerCommand(Tick(0L), player1, CommandPayload.SpawnUnit(tankKind, Vec2.fromInts(6, 10))),
        PlayerCommand(Tick(0L), player2, CommandPayload.SpawnUnit(targetKind, Vec2.fromInts(12, 10))),
        PlayerCommand(Tick(0L), player2, CommandPayload.SpawnUnit(targetKind, Vec2.fromInts(13, 10))),
        PlayerCommand(Tick(0L), player2, CommandPayload.SpawnUnit(outpostKind, Vec2.fromInts(12, 11))),
      ),
    )

    val (finalState, events) = Simulation.runScript(freshMatch, rules, script, 25L)
    assertEquals(finalState.entityCount, 2)
    assertEquals(finalState.playerOf(player1).map(_.buildingCount), Some(1))
    assertEquals(finalState.playerOf(player2).map(_.buildingCount), Some(0))
    assertEquals(finalState.outcome, MatchOutcome.Won(player1))
    assert(events.contains(GameEvent.MatchEnded(MatchOutcome.Won(player1))))
    assert(events.exists:
      case GameEvent.ProjectileImpacted(_, splash) => splash == Fixed.fromInt(TankSplashRadius)
      case _                                       => false
    )

  test("AttackMove engages enemies along the path and resumes moving once cleared"):
    val destination: Vec2 = Vec2.fromInts(18, 10)
    val tankId: EntityId = EntityId(2)
    val script: Map[Tick, Vector[PlayerCommand]] = Map(
      Tick(0L) -> Vector(
        PlayerCommand(Tick(0L), player1, CommandPayload.SpawnUnit(outpostKind, Vec2.fromInts(2, 2))),
        PlayerCommand(Tick(0L), player1, CommandPayload.SpawnUnit(tankKind, Vec2.fromInts(3, 10))),
        PlayerCommand(Tick(0L), player2, CommandPayload.SpawnUnit(outpostKind, Vec2.fromInts(10, 10))),
      ),
      Tick(1L) -> Vector(
        PlayerCommand(
          Tick(1L),
          player1,
          CommandPayload.IssueOrder(Vector(tankId), UnitOrder.AttackMove(destination), queued = false),
        ),
      ),
    )

    val (finalState, _) = Simulation.runScript(freshMatch, rules, script, 140L)
    assertEquals(finalState.entityCount, 2)
    assertEquals(finalState.outcome, MatchOutcome.Won(player1))
    val tankPos: Vec2 = finalState.entityOf(tankId).get.transform.position
    assert(tankPos.distanceTo(destination) <= Fixed.One, s"Expected tank near $destination, got $tankPos")

  test("per-player VisionGrid reveals sight radius and transitions Visible -> Shroud when unit moves away"):
    val startPos: Vec2 = Vec2.fromInts(4, 4)
    val farPos: Vec2 = Vec2.fromInts(18, 18)
    val script: Map[Tick, Vector[PlayerCommand]] = Map(
      Tick(0L) -> Vector(
        PlayerCommand(Tick(0L), player1, CommandPayload.SpawnUnit(duelistKind, startPos)),
      ),
      Tick(2L) -> Vector(
        PlayerCommand(
          Tick(2L),
          player1,
          CommandPayload.IssueOrder(Vector(EntityId.First), UnitOrder.MoveTo(farPos), queued = false),
        ),
      ),
    )

    val (earlyState, _) = Simulation.runScript(freshMatch, rules, script, 2L)
    val p1EarlyVision: VisionGrid = earlyState.fogOfWar(player1.value)
    assertEquals(p1EarlyVision.visibilityAt(4, 4), VisionGrid.Visible)
    assertEquals(p1EarlyVision.visibilityAt(18, 18), VisionGrid.Unexplored)

    val (lateState, _) = Simulation.runScript(freshMatch, rules, script, 140L)
    val p1LateVision: VisionGrid = lateState.fogOfWar(player1.value)
    assertEquals(p1LateVision.visibilityAt(4, 4), VisionGrid.Shroud)
    assertEquals(p1LateVision.visibilityAt(18, 18), VisionGrid.Visible)

  test("AcquiredTargets merges ordered shards and distinguishes hits, NoTarget, and NotScanned"):
    val shard1: AcquiredTargets = AcquiredTargets.fromSortedArrays(Array(2, 5), Array(10, AcquiredTargets.NoTarget))
    val shard2: AcquiredTargets = AcquiredTargets.Empty
    val shard3: AcquiredTargets = AcquiredTargets.fromSortedArrays(Array(9, 14), Array(20, 21))

    val merged: AcquiredTargets = AcquiredTargets.merge(Vector(shard1, shard2, shard3))
    assertEquals(merged.size, 4)
    assertEquals(merged.lookup(2), 10)
    assertEquals(merged.lookup(5), AcquiredTargets.NoTarget)
    assertEquals(merged.lookup(9), 20)
    assertEquals(merged.lookup(14), 21)
    assertEquals(merged.lookup(1), AcquiredTargets.NotScanned)
    assertEquals(merged.lookup(7), AcquiredTargets.NotScanned)
    assertEquals(merged.lookup(99), AcquiredTargets.NotScanned)

  test("MovementPhase hands off AttackMove acquisition results to CombatPhase"):
    val setupScript: Map[Tick, Vector[PlayerCommand]] = Map(
      Tick(0L) -> Vector(
        PlayerCommand(Tick(0L), player1, CommandPayload.SpawnUnit(duelistKind, Vec2.fromInts(10, 10))),
        PlayerCommand(Tick(0L), player2, CommandPayload.SpawnUnit(targetKind, Vec2.fromInts(13, 10))),
      ),
      Tick(1L) -> Vector(
        PlayerCommand(
          Tick(1L),
          player1,
          CommandPayload.IssueOrder(
            Vector(EntityId.First),
            UnitOrder.AttackMove(Vec2.fromInts(20, 10)),
            queued = false,
          ),
        ),
      ),
    )

    val (afterSetup, _) = Simulation.runScript(freshMatch, rules, setupScript, 1L)
    val duelistId: EntityId = EntityId.First
    val dummyId: EntityId = duelistId.next
    val (cmdDeltas, _) = CommandPhase.run(afterSetup, setupScript(Tick(1L)), rules)
    val (withOrder, _) = Reducer.applyDeltas(afterSetup, cmdDeltas, rules)

    val (moveDeltas, _, acquired) = MovementPhase.runWithTargets(withOrder, rules)
    assertEquals(acquired.lookup(duelistId.value), dummyId.value)
    assertEquals(acquired.lookup(dummyId.value), AcquiredTargets.NotScanned)

    val (afterMove, _) = Reducer.applyDeltas(withOrder, moveDeltas, rules)

    // Pre-acquired hit fires at the handed-off target
    val (_, eventsWithHit) = CombatPhase.run(afterMove, rules, acquired)
    assert(eventsWithHit.exists:
      case GameEvent.WeaponFired(a, t, _, _) => a == duelistId && t == dummyId
      case _                                 => false
    )

    // Pre-acquired NoTarget suppresses rescanning in CombatPhase
    val noTargetTable: AcquiredTargets =
      AcquiredTargets.fromSortedArrays(Array(duelistId.value), Array(AcquiredTargets.NoTarget))
    val (_, eventsWithNoTarget) = CombatPhase.run(afterMove, rules, noTargetTable)
    assert(!eventsWithNoTarget.exists:
      case _: GameEvent.WeaponFired => true
      case _                        => false
    )

    // Empty table (NotScanned) falls back cleanly to findNearestEnemy
    val (_, eventsFallback) = CombatPhase.run(afterMove, rules, AcquiredTargets.Empty)
    assert(eventsFallback.exists:
      case GameEvent.WeaponFired(a, t, _, _) => a == duelistId && t == dummyId
      case _                                 => false
    )

  test("CombatPhase skips target acquisition while weapon is on cooldown and acquires once ready"):
    val setupScript: Map[Tick, Vector[PlayerCommand]] = Map(
      Tick(0L) -> Vector(
        PlayerCommand(Tick(0L), player1, CommandPayload.SpawnUnit(duelistKind, Vec2.fromInts(10, 10))),
        PlayerCommand(Tick(0L), player2, CommandPayload.SpawnUnit(targetKind, Vec2.fromInts(12, 10))),
        PlayerCommand(Tick(0L), player2, CommandPayload.SpawnUnit(targetKind, Vec2.fromInts(13, 10))),
      ),
    )
    // Tick 0 spawns + builds spatialGrid; Tick 1 Duelist fires at dummy1 (hp 20 -> 10) and enters cooldown = 10
    val (afterFirstShot, _) = Simulation.runScript(freshMatch, rules, setupScript, 2L)
    val duelistId: EntityId = EntityId.First
    val dummy1Id: EntityId = duelistId.next
    val dummy2Id: EntityId = dummy1Id.next
    assertEquals(afterFirstShot.combat.get(duelistId.value), Some(CombatState(CooldownTicks, Some(dummy1Id))))

    // While cooling down, cooldown decrements without firing or rescanning (even if dummy1 died mid-cooldown)
    val (withoutDummy1, _) = Reducer.applyDeltas(afterFirstShot, Vector(WorldDelta.DestroyEntity(dummy1Id)), rules)
    val (coolDeltas, coolEvents) = CombatPhase.run(withoutDummy1, rules)
    val (afterCool, _) = Reducer.applyDeltas(withoutDummy1, coolDeltas, rules)
    assertEquals(afterCool.combat.get(duelistId.value), Some(CombatState(CooldownTicks - 1, Some(dummy1Id))))
    assert(coolEvents.isEmpty)

    // Once cooldown reaches 1 -> 0, Duelist immediately acquires dummy2 and fires
    val readyDelta: WorldDelta = WorldDelta.SetCombatState(duelistId, CombatState(1, Some(dummy1Id)))
    val (readyState, _) = Reducer.applyDeltas(afterCool, Vector(readyDelta), rules)
    val (_, fireEvents) = CombatPhase.run(readyState, rules)
    assert(fireEvents.exists:
      case GameEvent.WeaponFired(a, t, _, _) => a == duelistId && t == dummy2Id
      case _                                 => false
    )

  test("HoldPosition fires at in-range enemies without chasing out-of-range enemies"):
    val holdPos: Vec2 = Vec2.fromInts(10, 10)
    val outOfRangePos: Vec2 = Vec2(Fixed.fromRatio(33L, 2L), Fixed.fromInt(10)) // dist 6.5 > effective 5.75, <= acq 7
    val duelistId: EntityId = EntityId.First

    val noChaseScript: Map[Tick, Vector[PlayerCommand]] = Map(
      Tick(0L) -> Vector(
        PlayerCommand(Tick(0L), player1, CommandPayload.SpawnUnit(duelistKind, holdPos)),
        PlayerCommand(Tick(0L), player2, CommandPayload.SpawnUnit(targetKind, outOfRangePos)),
      ),
      Tick(1L) -> Vector(
        PlayerCommand(
          Tick(1L),
          player1,
          CommandPayload.IssueOrder(Vector(duelistId), UnitOrder.HoldPosition, queued = false),
        ),
      ),
    )
    val (afterNoChase, noChaseEvents) = Simulation.runScript(freshMatch, rules, noChaseScript, 15L)
    assertEquals(afterNoChase.entityOf(duelistId).get.transform.position, holdPos)
    assert(!noChaseEvents.exists:
      case _: GameEvent.WeaponFired => true
      case _                        => false
    )

    // When a larger enemy is in weapon range while a smaller enemy is closer center-to-center but out of range,
    // HoldPosition skips the out-of-range enemy and shoots the in-range Tank without moving.
    val nearMissDummyPos: Vec2 = Vec2(Fixed.fromRatio(159L, 10L), Fixed.fromInt(10)) // dist 5.9 > 5 + 0.375 + 0.375
    val inRangeTankPos: Vec2 = Vec2(Fixed.fromInt(16), Fixed.fromInt(10)) // dist 6.0 <= 5 + 0.375 + 0.75 = 6.125
    val tankId: EntityId = EntityId(3)
    val rangeSelectScript: Map[Tick, Vector[PlayerCommand]] = Map(
      Tick(0L) -> Vector(
        PlayerCommand(Tick(0L), player1, CommandPayload.SpawnUnit(duelistKind, holdPos)),
        PlayerCommand(Tick(0L), player2, CommandPayload.SpawnUnit(targetKind, nearMissDummyPos)),
        PlayerCommand(Tick(0L), player2, CommandPayload.SpawnUnit(tankKind, inRangeTankPos)),
      ),
      Tick(1L) -> Vector(
        PlayerCommand(
          Tick(1L),
          player1,
          CommandPayload.IssueOrder(Vector(duelistId), UnitOrder.HoldPosition, queued = false),
        ),
      ),
    )
    val (afterRangeSelect, rangeEvents) = Simulation.runScript(freshMatch, rules, rangeSelectScript, 3L)
    assertEquals(afterRangeSelect.entityOf(duelistId).get.transform.position, holdPos)
    assert(rangeEvents.exists:
      case GameEvent.WeaponFired(a, t, _, _) => a == duelistId && t == tankId
      case _                                 => false
    )

  test("Patrol engages enemies via AcquiredTargets handoff, resumes route, and is bit-identical across runs"):
    val startPos: Vec2 = Vec2.fromInts(4, 10)
    val patrolTarget: Vec2 = Vec2.fromInts(16, 10)
    val enemyPos: Vec2 = Vec2.fromInts(9, 13)
    val duelistId: EntityId = EntityId.First
    val dummyId: EntityId = duelistId.next

    val script: Map[Tick, Vector[PlayerCommand]] = Map(
      Tick(0L) -> Vector(
        PlayerCommand(Tick(0L), player1, CommandPayload.SpawnUnit(duelistKind, startPos)),
        PlayerCommand(Tick(0L), player2, CommandPayload.SpawnUnit(targetKind, enemyPos)),
      ),
      Tick(1L) -> Vector(
        PlayerCommand(
          Tick(1L),
          player1,
          CommandPayload.IssueOrder(Vector(duelistId), UnitOrder.Patrol(patrolTarget), queued = false),
        ),
      ),
    )

    // Verify MovementPhase records Patrol acquisition in AcquiredTargets once enemy is within acquisitionRange
    val (afterSetup, _) = Simulation.runScript(freshMatch, rules, script, 2L)
    val (moveDeltas, _, acquired) = MovementPhase.runWithTargets(afterSetup, rules)
    assertEquals(acquired.lookup(duelistId.value), dummyId.value)
    assert(moveDeltas.nonEmpty)

    // Full run: Duelist kills Dummy, reaches patrolTarget, and reverses back toward startPos
    val (stateA, eventsA) = Simulation.runScript(freshMatch, rules, script, 100L)
    val (stateB, eventsB) = Simulation.runScript(freshMatch, rules, script, 100L)

    assert(stateA.entityOf(dummyId).isEmpty, "Expected patrolling Duelist to destroy enemy Dummy")
    assertEquals(
      stateA.orders.get(duelistId.value).flatMap(_.current),
      Some(UnitOrder.Patrol(startPos, Some(patrolTarget))),
    )
    assertEquals(StateHash.compute(stateA), StateHash.compute(stateB))
    assertEquals(eventsA, eventsB)

  test("high-ground unit shoots down freely while low-ground unit requires high-ground or air spotting"):
    val cliffMap: StaticMap = StaticMap.fromBuilder(MapSize, MapSize): (x, _) =>
      if x < 10 then Tile.openAt(0)
      else if x == 10 then Tile.wallAt(1)
      else Tile.openAt(1)

    val airScoutKind: UnitKindId = UnitKindId(4)
    val toughDuelist: UnitSpec = UnitSpec(
      kind = duelistKind,
      name = "Duelist",
      maxHp = Fixed.fromInt(100),
      moveSpeed = Fixed.fromInt(4),
      radius = Fixed.fromRatio(3L, 8L),
      supplyCost = 1,
      layer = MovementLayer.Ground,
      weapon = Some(
        WeaponSpec(damage = Fixed.fromInt(MarineDamage), range = Fixed.fromInt(5), cooldownTicks = CooldownTicks),
      ),
      sightRange = Fixed.fromInt(8),
    )
    val airScout: UnitSpec = UnitSpec(
      kind = airScoutKind,
      name = "Scout",
      maxHp = Fixed.fromInt(75),
      moveSpeed = Fixed.fromInt(6),
      radius = Fixed.Half,
      supplyCost = 2,
      layer = MovementLayer.Air,
      sightRange = Fixed.fromInt(8),
    )
    val cliffRules: GameRules = GameRules.fromSpecs(Seq(toughDuelist, airScout), cliffMap)

    val p1Id: EntityId = EntityId.First
    val p2Id: EntityId = p1Id.next
    val lowPos: Vec2 = Vec2.fromInts(8, 10)
    val highPos: Vec2 = Vec2.fromInts(12, 10) // dist 4 <= weapon range 5, separated by cliff wall at x=10

    // Without spotting, P2 (high ground) fires at P1 (low ground), while P1 cannot fire back or hold Attack order
    val unspottedScript: Map[Tick, Vector[PlayerCommand]] = Map(
      Tick(0L) -> Vector(
        PlayerCommand(Tick(0L), player1, CommandPayload.SpawnUnit(duelistKind, lowPos)),
        PlayerCommand(Tick(0L), player2, CommandPayload.SpawnUnit(duelistKind, highPos)),
      ),
      Tick(1L) -> Vector(
        PlayerCommand(Tick(1L), player1, CommandPayload.IssueOrder(Vector(p1Id), UnitOrder.Attack(p2Id), false)),
      ),
    )
    val (afterUnspotted, unspottedEvents) = Simulation.runScript(freshMatch, cliffRules, unspottedScript, 4L)
    assert(unspottedEvents.exists:
      case GameEvent.WeaponFired(a, t, _, _) => a == p2Id && t == p1Id
      case _                                 => false
    )
    assert(!unspottedEvents.exists:
      case GameEvent.WeaponFired(a, _, _, _) => a == p1Id
      case _                                 => false
    )
    assertEquals(afterUnspotted.orders.get(p1Id.value), Some(OrderQueue.Empty))

    // Once Player 1 spawns an Air Scout spotting the plateau, Player 1's low-ground Duelist fires up the cliff
    // (CommandPhase sorts spawns by playerId: P1 Duelist = 1, P1 Air Scout = 2, P2 Duelist = 3)
    val spottedP2Id: EntityId = EntityId(3)
    val spottedScript: Map[Tick, Vector[PlayerCommand]] = Map(
      Tick(0L) -> Vector(
        PlayerCommand(Tick(0L), player1, CommandPayload.SpawnUnit(duelistKind, lowPos)),
        PlayerCommand(Tick(0L), player1, CommandPayload.SpawnUnit(airScoutKind, Vec2.fromInts(10, 10))),
        PlayerCommand(Tick(0L), player2, CommandPayload.SpawnUnit(duelistKind, highPos)),
      ),
    )
    val (spottedA, spottedEventsA) = Simulation.runScript(freshMatch, cliffRules, spottedScript, 3L)
    val (spottedB, spottedEventsB) = Simulation.runScript(freshMatch, cliffRules, spottedScript, 3L)
    assert(spottedEventsA.exists:
      case GameEvent.WeaponFired(a, t, _, _) => a == p1Id && t == spottedP2Id
      case _                                 => false
    )
    assertEquals(StateHash.compute(spottedA), StateHash.compute(spottedB))
    assertEquals(spottedEventsA, spottedEventsB)

  test("destroying all opponent buildings triggers victory even when opponent units still survive"):
    val baseKind: UnitKindId = UnitKinds.CommandBase
    val depotKind: UnitKindId = UnitKinds.SupplyDepot
    val bldgRules: GameRules = GameRules.fromSpecs(
      Seq(
        UnitSpec(
          UnitKinds.Marine,
          "Marine",
          Fixed.fromInt(45),
          Fixed.fromInt(4),
          Fixed.Half,
          1,
          MovementLayer.Ground,
        ),
        UnitSpec(
          baseKind,
          "Command Base",
          Fixed.fromInt(100),
          Fixed.Zero,
          Fixed.fromInt(2),
          0,
          MovementLayer.Ground,
          footprintTiles = 4,
          isDropoff = true,
        ),
        UnitSpec(
          depotKind,
          "Supply Depot",
          Fixed.fromInt(100),
          Fixed.Zero,
          Fixed.One,
          0,
          MovementLayer.Ground,
          footprintTiles = 2,
        ),
      ),
      StaticMap.open(32, 32),
    )

    // P1: Base(1); P2: Base(2), Depot(3), Marine(4)
    val script: Map[Tick, Vector[PlayerCommand]] = Map(
      Tick(0L) -> Vector(
        PlayerCommand(Tick(0L), player1, CommandPayload.SpawnUnit(baseKind, Vec2.fromInts(6, 6))),
        PlayerCommand(Tick(0L), player2, CommandPayload.SpawnUnit(baseKind, Vec2.fromInts(20, 6))),
        PlayerCommand(Tick(0L), player2, CommandPayload.SpawnUnit(depotKind, Vec2.fromInts(20, 14))),
        PlayerCommand(Tick(0L), player2, CommandPayload.SpawnUnit(UnitKinds.Marine, Vec2.fromInts(24, 24))),
      ),
      // Destroy only P2's Base(2) -> P2 still owns Depot(3), so match continues
      Tick(1L) -> Vector(
        PlayerCommand(Tick(1L), player1, CommandPayload.DebugDealDamage(EntityId(2), Fixed.fromInt(200))),
      ),
    )
    val (afterFirstDestroy, _) = Simulation.runScript(freshMatch, bldgRules, script, 3L)
    assertEquals(afterFirstDestroy.outcome, MatchOutcome.Ongoing)
    assert(afterFirstDestroy.entityOf(EntityId(4)).isDefined)

    // Destroy P2's last remaining building Depot(3) -> P1 wins immediately despite P2's surviving Marine(4)
    val (afterAllBuildingsDestroyed, events) = Simulation.step(
      afterFirstDestroy,
      Vector(
        PlayerCommand(afterFirstDestroy.tick, player1, CommandPayload.DebugDealDamage(EntityId(3), Fixed.fromInt(200))),
      ),
      bldgRules,
    )
    assertEquals(afterAllBuildingsDestroyed.outcome, MatchOutcome.Won(player1))
    assert(afterAllBuildingsDestroyed.entityOf(EntityId(4)).isDefined)
    assert(events.contains(GameEvent.MatchEnded(MatchOutcome.Won(player1))))

  test("simultaneous destruction of both players' last buildings ends the match in an explicit Draw"):
    val baseKind: UnitKindId = UnitKinds.CommandBase
    val bldgRules: GameRules = GameRules.fromSpecs(
      Seq(
        UnitSpec(
          baseKind,
          "Command Base",
          Fixed.fromInt(100),
          Fixed.Zero,
          Fixed.fromInt(2),
          0,
          MovementLayer.Ground,
          footprintTiles = 4,
          isDropoff = true,
        ),
      ),
      StaticMap.open(32, 32),
    )
    val script: Map[Tick, Vector[PlayerCommand]] = Map(
      Tick(0L) -> Vector(
        PlayerCommand(Tick(0L), player1, CommandPayload.SpawnUnit(baseKind, Vec2.fromInts(6, 6))),
        PlayerCommand(Tick(0L), player2, CommandPayload.SpawnUnit(baseKind, Vec2.fromInts(20, 6))),
      ),
      Tick(1L) -> Vector(
        PlayerCommand(Tick(1L), player1, CommandPayload.DebugDealDamage(EntityId(1), Fixed.fromInt(200))),
        PlayerCommand(Tick(1L), player2, CommandPayload.DebugDealDamage(EntityId(2), Fixed.fromInt(200))),
      ),
    )
    val (finalState, events) = Simulation.runScript(freshMatch, bldgRules, script, 3L)
    assertEquals(finalState.outcome, MatchOutcome.Draw)
    assertEquals(events.filter(_.tag == GameEvent.MatchEndedTag), Vector(GameEvent.MatchEnded(MatchOutcome.Draw)))

    // Draw is terminal: later ticks neither change the outcome nor re-emit MatchEnded
    val (laterState, laterEvents) = Simulation.step(finalState, Vector.empty, bldgRules)
    assertEquals(laterState.outcome, MatchOutcome.Draw)
    assert(!laterEvents.exists(_.tag == GameEvent.MatchEndedTag))

    // Determinism: identical script replays to a bit-identical state and event stream
    val (replayState, replayEvents) = Simulation.runScript(freshMatch, bldgRules, script, 3L)
    assertEquals(StateHash.compute(replayState), StateHash.compute(finalState))
    assertEquals(replayEvents, events)

end CombatAndVisionSuite
