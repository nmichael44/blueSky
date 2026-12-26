package bluesky.ui

import bluesky.core.math.Vec2
import bluesky.core.model.*
import bluesky.core.scenario.{ Skirmish160x160, Skirmish80x56 }
import bluesky.core.sim.{ CommandPayload, PlayerCommand, Reducer, Simulation, WorldDelta }
import munit.FunSuite
import scala.collection.immutable.IntMap

final class WorkerSaturationSuite extends FunSuite:
  private inline val SampleSeed = 42L

  private val cam: Camera =
    Camera(focusX = 16.0, focusY = 140.0, distance = Camera.DefaultDistance, Viewport(1280.0, 820.0, 40.0))

  private val spriteKinds160: IntMap[SpriteKind] =
    SpriteKind.resolveAll(Skirmish160x160.rules, SpriteKind.DefaultCatalog)

  private val spriteKinds80: IntMap[SpriteKind] =
    SpriteKind.resolveAll(Skirmish80x56.rules, SpriteKind.DefaultCatalog)

  test("initial Skirmish160x160 and Skirmish80x56 show mineral saturation only for the controlled player's base"):
    val state160: GameState = Skirmish160x160.buildInitialState(SampleSeed)
    val badges160: Vector[SaturationBadge] =
      WorkerSaturation.badgesFor(state160, Skirmish160x160.Player1, cam, spriteKinds160)
    assertEquals(badges160.size, 1)
    assertEquals(badges160.head.label, "8/16")
    assertEquals(badges160.head.level, SaturationLevel.Under)

    val state80: GameState = Skirmish80x56.buildInitialState(SampleSeed)
    val badges80: Vector[SaturationBadge] =
      WorkerSaturation.badgesFor(state80, Skirmish80x56.Player1, cam, spriteKinds80)
    assertEquals(badges80.size, 1)
    assertEquals(badges80.head.label, "4/10")
    assertEquals(badges80.head.level, SaturationLevel.Under)

  test("completed refinery shows gas worker count out of 3 with Under, Optimal, and Over levels"):
    val initial: GameState = Skirmish160x160.buildInitialState(SampleSeed)
    val p1: PlayerId = Skirmish160x160.Player1
    val p1BasePos: Vec2 = Skirmish160x160.basePositions(p1.value)

    val (geyserId, geyserPos) = initial.resources.iterator
      .collect:
        case (id, node) if node.kind == ResourceKind.Gas =>
          (EntityId(id), initial.entities(id).transform.position)
      .minBy((_, pos) => pos.distanceSquaredTo(p1BasePos))

    // Bare geyser produces no refinery badge
    assertEquals(WorkerSaturation.badgesFor(initial, p1, cam, spriteKinds160).size, 1)

    // Unfinished refinery produces no badge
    val unfinishedAnchor: TileCoord = TileCoord(geyserPos.x.floorInt - 1, geyserPos.y.floorInt - 1)
    val (withSite, _) = Reducer.applyDeltas(
      initial,
      Vector(WorldDelta.StartBuilding(UnitKinds.Refinery, p1, unfinishedAnchor, builderId = None)),
      Skirmish160x160.rules,
    )
    val refineryId: EntityId = initial.nextEntityId
    assert(withSite.underConstruction.contains(refineryId.value))
    assertEquals(WorkerSaturation.badgesFor(withSite, p1, cam, spriteKinds160).size, 1)

    // Completed refinery shows 0/3
    val (withRefinery, _) = Reducer.applyDeltas(
      withSite,
      Vector(WorldDelta.SetConstructionState(refineryId, None)),
      Skirmish160x160.rules,
    )
    def refineryBadge(state: GameState): SaturationBadge =
      WorkerSaturation
        .badgesFor(state, p1, cam, spriteKinds160)
        .find(_.buildingId == refineryId)
        .getOrElse(fail("Expected refinery saturation badge"))
    end refineryBadge

    assertEquals(refineryBadge(withRefinery).label, "0/3")
    assertEquals(refineryBadge(withRefinery).level, SaturationLevel.Under)

    val workers: Vector[EntityId] = withRefinery.entities.iterator
      .collect { case (id, base) if base.owner == p1 && base.spec.isWorker => EntityId(id) }
      .toVector

    def sendToGas(count: Int): GameState =
      val cmd: PlayerCommand = PlayerCommand(
        withRefinery.tick,
        p1,
        CommandPayload.IssueOrder(workers.take(count), UnitOrder.Gather(geyserId), queued = false),
      )
      Simulation.step(withRefinery, Vector(cmd), Skirmish160x160.rules)._1
    end sendToGas

    val twoGas: GameState = sendToGas(2)
    assertEquals(refineryBadge(twoGas).label, "2/3")
    assertEquals(refineryBadge(twoGas).level, SaturationLevel.Under)
    assertEquals(WorkerSaturation.badgesFor(twoGas, p1, cam, spriteKinds160).head.label, "6/16")

    val threeGas: GameState = sendToGas(3)
    assertEquals(refineryBadge(threeGas).label, "3/3")
    assertEquals(refineryBadge(threeGas).level, SaturationLevel.Optimal)

    val fourGas: GameState = sendToGas(4)
    assertEquals(refineryBadge(fourGas).label, "4/3")
    assertEquals(refineryBadge(fourGas).level, SaturationLevel.Over)

    // Exhausted geyser hides the refinery badge
    val remaining: Int = fourGas.resources(geyserId.value).remaining
    val (exhausted, _) = Reducer.applyDeltas(
      fourGas,
      Vector(WorldDelta.DepleteResource(geyserId, remaining, p1)),
      Skirmish160x160.rules,
    )
    assert(WorkerSaturation.badgesFor(exhausted, p1, cam, spriteKinds160).forall(_.buildingId != refineryId))

  test("depleting a mineral patch reduces the Command Base optimal count by 2"):
    val initial: GameState = Skirmish160x160.buildInitialState(SampleSeed)
    val p1: PlayerId = Skirmish160x160.Player1
    val p1BasePos: Vec2 = Skirmish160x160.basePositions(p1.value)
    val (patchId, patchNode) = initial.resources.iterator
      .collect { case (id, node) if node.kind == ResourceKind.Minerals => (EntityId(id), node) }
      .minBy((id, _) => initial.entities(id.value).transform.position.distanceSquaredTo(p1BasePos))

    val (afterDeplete, _) = Reducer.applyDeltas(
      initial,
      Vector(WorldDelta.DepleteResource(patchId, patchNode.remaining, p1)),
      Skirmish160x160.rules,
    )
    val badge: SaturationBadge = WorkerSaturation.badgesFor(afterDeplete, p1, cam, spriteKinds160).head
    assertEquals(badge.optimal, 14)

  test("mineral patches associate with the nearest completed expansion base"):
    val initial: GameState = Skirmish160x160.buildInitialState(SampleSeed)
    val p1: PlayerId = Skirmish160x160.Player1
    val naturalAnchor: TileCoord = Skirmish160x160.ExpansionAnchors.head
    val naturalCenter: Vec2 = Vec2.fromInts(naturalAnchor.x + 2, naturalAnchor.y + 2)
    val (withNatural, _) = Reducer.applyDeltas(
      initial,
      Vector(WorldDelta.SpawnEntity(UnitKinds.CommandBase, p1, naturalCenter)),
      Skirmish160x160.rules,
    )
    val badges: Vector[SaturationBadge] = WorkerSaturation.badgesFor(withNatural, p1, cam, spriteKinds160)
    assertEquals(badges.size, 2)
    assertEquals(badges.map(_.label), Vector("8/16", "0/16"))

end WorkerSaturationSuite
