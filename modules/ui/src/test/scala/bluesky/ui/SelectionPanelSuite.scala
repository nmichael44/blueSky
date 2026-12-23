package bluesky.ui

import bluesky.core.math.Vec2
import bluesky.core.model.*
import bluesky.core.scenario.Skirmish80x56
import bluesky.core.sim.{ CommandPayload, PlayerCommand, Simulation }
import munit.FunSuite
import scala.annotation.switch
import scala.collection.immutable.IntMap

final class SelectionPanelSuite extends FunSuite:
  private val p1: PlayerId = Skirmish80x56.Player1
  private val spriteKinds: IntMap[SpriteKind] = SpriteKind.resolveAll(Skirmish80x56.rules, SpriteKind.DefaultCatalog)

  test("layoutFor centers panel between minimap/groups and CommandCard, collapsing if too narrow"):
    val rectOpt: Option[SelectionPanelRect] = SelectionPanel.layoutFor(1280.0, 820.0, 260.0, 880.0)
    assert(rectOpt.isDefined)
    val rect: SelectionPanelRect = rectOpt.get
    assert(rect.x >= 260.0 + SelectionPanel.SideClearance)
    assert(rect.x + rect.w <= 880.0 - SelectionPanel.SideClearance)

    val tooNarrow: Option[SelectionPanelRect] = SelectionPanel.layoutFor(500.0, 400.0, 250.0, 320.0)
    assertEquals(tooNarrow, None)

  test("viewFor builds multi-unit wireframe slots, hit-tests clicks, and filters same kind"):
    val state: GameState = Skirmish80x56.buildInitialState(Skirmish80x56.DefaultSeed)
    val p1Units: Set[EntityId] = state.entities.iterator
      .collect:
        case (id, base) if base.owner == p1 && !base.spec.isBuilding => EntityId(id)
      .toSet

    val view: SelectionView = SelectionPanel.viewFor(state, Skirmish80x56.rules, spriteKinds, p1, p1Units, None)
    assertEquals(view.tag, SelectionView.EntitiesTag)
    val entities: SelectionView.Entities = view.asInstanceOf[SelectionView.Entities]
    assertEquals(entities.totalCount, p1Units.size)
    assertEquals(entities.slots.size, math.min(p1Units.size, SelectionPanel.MaxVisibleSlots))
    assertEquals(entities.singleDetail, None)

    val rect: SelectionPanelRect = SelectionPanel.layoutFor(1280.0, 820.0, 260.0, 880.0).get
    val (sx0, sy0) = SelectionPanel.slotOrigin(rect, 0)
    assertEquals(
      SelectionPanel.hitTestSlot(sx0 + 10.0, sy0 + 10.0, rect, entities.slots),
      Some(entities.slots(0).entityId),
    )

    val sameKind: Set[EntityId] = SelectionPanel.filterSameKind(entities.slots(0).entityId, state, p1Units)
    assert(sameKind.nonEmpty && sameKind.size < p1Units.size)

  test("viewFor inspects neutral Mineral Patch when no friendly entities are selected"):
    val state: GameState = Skirmish80x56.buildInitialState(Skirmish80x56.DefaultSeed)
    val mineralId: EntityId = EntityId(
      state.resources.collectFirst { case (id, n) if n.kind.tag == ResourceKind.MineralsTag => id }.get,
    )
    val view: SelectionView =
      SelectionPanel.viewFor(state, Skirmish80x56.rules, spriteKinds, p1, Set.empty, Some(mineralId))
    (view.tag: @switch) match
      case SelectionView.ResourceTag =>
        val res: InspectedResource = view.asInstanceOf[SelectionView.Resource].info
        assertEquals(res.entityId, mineralId)
        assertEquals(res.kind, ResourceKind.Minerals)
        assert(res.remaining > 0)
      case other =>
        fail(s"Expected SelectionView.Resource, got tag $other")

  test("a selected refinery shows how much gas is left under it"):
    val initial: GameState = Skirmish80x56.buildInitialState(Skirmish80x56.DefaultSeed)
    val (geyserId, geyser) = initial.resources.find((_, node) => node.kind == ResourceKind.Gas).get
    val at: Vec2 = initial.entities(geyserId).transform.position
    val refineryId: EntityId = initial.nextEntityId
    val spawn: PlayerCommand = PlayerCommand(initial.tick, p1, CommandPayload.SpawnUnit(UnitKinds.Refinery, at))
    val (built, _) = Simulation.step(initial, Vector(spawn), Skirmish80x56.rules)
    def gasShown(state: GameState): Option[(Option[String], Double)] =
      SelectionPanel.viewFor(state, Skirmish80x56.rules, spriteKinds, p1, Set(refineryId), None) match
        case entities: SelectionView.Entities => entities.singleDetail.map(d => (d.progressLabel, d.progressRatio))
        case _                                => None
    end gasShown

    val halfEmpty: ResourceNode = built.resources(geyserId).copy(remaining = geyser.remaining / 2)
    assertEquals(gasShown(built), Some((Some("Gas: 2000"), 1.0)))
    assertEquals(
      gasShown(built.copy(resources = built.resources.updated(geyserId, halfEmpty))),
      Some((Some("Gas: 1000"), 0.5)),
    )
    assertEquals(
      gasShown(built.copy(resources = built.resources - geyserId)),
      Some((Some("Geyser exhausted"), 0.0)),
    )

end SelectionPanelSuite
