package bluesky.ui

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.*
import bluesky.core.scenario.Skirmish80x56
import bluesky.core.sim.{ CommandPayload, PlayerCommand, Simulation }
import bluesky.core.world.StaticMap
import munit.FunSuite

final class CommandCardSuite extends FunSuite:
  private val player1: PlayerId = PlayerId(1)
  private val workerKind: UnitKindId = UnitKindId(1)
  private val marineKind: UnitKindId = UnitKindId(2)
  private val scoutKind: UnitKindId = UnitKindId(3)
  private val tankKind: UnitKindId = UnitKindId(4)
  private val depotKind: UnitKindId = UnitKindId(12)
  private val barracksKind: UnitKindId = UnitKindId(11)
  private val factoryKind: UnitKindId = UnitKindId(13)

  private val rules: GameRules = GameRules.fromSpecs(
    Seq(
      UnitSpec(
        workerKind,
        "Worker",
        Fixed.fromInt(45),
        Fixed.fromInt(4),
        Fixed.Half,
        1,
        MovementLayer.Ground,
        mineralCost = 50,
        buildTicks = 60,
        isWorker = true,
      ),
      UnitSpec(
        marineKind,
        "Marine",
        Fixed.fromInt(45),
        Fixed.fromInt(4),
        Fixed.Half,
        1,
        MovementLayer.Ground,
        mineralCost = 50,
        buildTicks = 80,
      ),
      UnitSpec(
        scoutKind,
        "Scout",
        Fixed.fromInt(75),
        Fixed.fromInt(6),
        Fixed.Half,
        2,
        MovementLayer.Air,
        mineralCost = 100,
        gasCost = 25,
        buildTicks = 100,
      ),
      UnitSpec(
        tankKind,
        "Artillery Tank",
        Fixed.fromInt(160),
        Fixed.fromInt(3),
        Fixed.fromRatio(3L, 4L),
        3,
        MovementLayer.Ground,
        mineralCost = 150,
        gasCost = 75,
        buildTicks = 140,
      ),
      UnitSpec(
        depotKind,
        "Supply Depot",
        Fixed.fromInt(250),
        Fixed.Zero,
        Fixed.One,
        0,
        MovementLayer.Ground,
        mineralCost = 100,
        buildTicks = 80,
        supplyProvided = 12,
        footprintTiles = 2,
      ),
      UnitSpec(
        barracksKind,
        "Barracks",
        Fixed.fromInt(350),
        Fixed.Zero,
        Fixed.fromInt(2),
        0,
        MovementLayer.Ground,
        mineralCost = 150,
        buildTicks = 120,
        footprintTiles = 3,
        trainableKinds = Vector(marineKind),
      ),
      UnitSpec(
        factoryKind,
        "Factory",
        Fixed.fromInt(420),
        Fixed.Zero,
        Fixed.fromInt(2),
        0,
        MovementLayer.Ground,
        mineralCost = 150,
        gasCost = 50,
        buildTicks = 160,
        footprintTiles = 3,
        prerequisites = Vector(barracksKind),
        trainableKinds = Vector(tankKind, scoutKind),
      ),
    ),
    StaticMap.open(24, 24),
  )

  test("selecting a Worker shows build buttons and gates Factory on Barracks tech prerequisite"):
    val empty: GameState = GameState.initial(
      1L,
      Vector(PlayerState(player1, minerals = 200, gas = 100, supplyUsed = 0, supplyCap = 20, buildingCount = 0)),
    )
    val (stateNoBarracks, _) = Simulation.step(
      empty,
      Vector(PlayerCommand(Tick.Zero, player1, CommandPayload.SpawnUnit(workerKind, Vec2.fromInts(4, 4)))),
      rules,
    )

    val (header, btnsWithoutTech) = CommandCard.buttonsFor(stateNoBarracks, rules, player1, Set(EntityId(1)), None)
    assertEquals(header, "Worker (Build)")
    val depotBtn: CardButton = btnsWithoutTech.find(_.title == "Depot").get
    val barracksBtn: CardButton = btnsWithoutTech.find(_.title == "Barracks").get
    val factoryBtn: CardButton = btnsWithoutTech.find(_.title == "Factory").get
    assert(depotBtn.enabled)
    assert(barracksBtn.enabled)
    assert(!factoryBtn.enabled)
    assertEquals(factoryBtn.statusNote, Some("Need Barracks"))

    // Once Barracks exists, Factory unlocks
    val (stateWithBarracks, _) = Simulation.step(
      stateNoBarracks,
      Vector(
        PlayerCommand(stateNoBarracks.tick, player1, CommandPayload.SpawnUnit(barracksKind, Vec2.fromInts(10, 10))),
      ),
      rules,
    )
    val (_, btnsWithTech) = CommandCard.buttonsFor(stateWithBarracks, rules, player1, Set(EntityId(1)), None)
    val unlockedFactory: CardButton = btnsWithTech.find(_.title == "Factory").get
    assert(unlockedFactory.enabled)
    assertEquals(unlockedFactory.hotkey, UiKey.E)

  test("a worker card offers Return Cargo [C], in a visible slot, only while a selected worker carries cargo"):
    val empty: GameState = GameState.initial(1L, Vector(PlayerState(player1, 200, 100, 0, 20, 0)))
    val spawn: PlayerCommand =
      PlayerCommand(Tick.Zero, player1, CommandPayload.SpawnUnit(workerKind, Vec2.fromInts(4, 4)))
    val (unloaded, _) = Simulation.step(empty, Vector(spawn), rules)
    val loaded: GameState = unloaded.copy(cargo = unloaded.cargo.updated(1, Cargo(ResourceKind.Gas, 5)))
    def returnCargoSlot(state: GameState): Int =
      val (_, btns) = CommandCard.buttonsFor(state, rules, player1, Set(EntityId(1)), None)
      btns.indexWhere(btn => btn.hotkey == UiKey.C && btn.action == CardAction.ReturnCargoSelected)
    end returnCargoSlot

    assertEquals(returnCargoSlot(unloaded), -1)
    val slot: Int = returnCargoSlot(loaded)
    assert(slot >= 0 && slot < CommandCard.Columns * CommandCard.Rows, s"Button in slot $slot")

  test("selecting a Factory exposes Tank [Q] and Scout [W] training buttons with resource checks"):
    val empty: GameState = GameState.initial(
      1L,
      Vector(PlayerState(player1, minerals = 200, gas = 40, supplyUsed = 0, supplyCap = 20, buildingCount = 0)),
    )
    val (state, _) = Simulation.step(
      empty,
      Vector(PlayerCommand(Tick.Zero, player1, CommandPayload.SpawnUnit(factoryKind, Vec2.fromInts(8, 8)))),
      rules,
    )
    val (header, btns) = CommandCard.buttonsFor(state, rules, player1, Set(EntityId(1)), None)
    assertEquals(header, "Factory (Train)")
    assertEquals(btns.size, 2)
    val tankBtn: CardButton = btns(0)
    val scoutBtn: CardButton = btns(1)
    assertEquals(tankBtn.title, "Tank")
    assertEquals(tankBtn.hotkey, UiKey.Q)
    assert(!tankBtn.enabled)
    assertEquals(tankBtn.statusNote, Some("Need Gas"))
    assertEquals(scoutBtn.title, "Scout")
    assertEquals(scoutBtn.hotkey, UiKey.W)
    assert(scoutBtn.enabled)

  test("placementAnchorFor centers footprints under cursor and hitTest locates Command Card buttons"):
    assertEquals(CommandCard.placementAnchorFor(10.4, 10.4, 2), TileCoord(9, 9))
    assertEquals(CommandCard.placementAnchorFor(10.5, 10.5, 3), TileCoord(9, 9))

    val buttons: Vector[CardButton] = Vector(
      CardButton(UiKey.Q, "Q", "Depot", "100M", None, enabled = true, CardAction.EnterBuildMode(depotKind)),
      CardButton(UiKey.W, "W", "Barracks", "150M", None, enabled = true, CardAction.EnterBuildMode(barracksKind)),
    )
    val w: Double = 1200.0
    val h: Double = 820.0
    val panelX: Double = w - CommandCard.PanelWidth - CommandCard.PanelMargin
    val panelY: Double = h - CommandCard.PanelHeight - CommandCard.PanelMargin
    val btn0X: Double = panelX + CommandCard.PanelPadding + 20.0
    val btn0Y: Double = panelY + CommandCard.PanelPadding + CommandCard.HeaderHeight + 20.0
    val btn1X: Double = btn0X + CommandCard.ButtonWidth + CommandCard.ButtonGap

    assertEquals(CommandCard.hitTest(btn0X, btn0Y, w, h, buttons).map(_.title), Some("Depot"))
    assertEquals(CommandCard.hitTest(btn1X, btn0Y, w, h, buttons).map(_.title), Some("Barracks"))
    assertEquals(CommandCard.hitTest(50.0, 50.0, w, h, buttons), None)

  test("selecting mobile combat units exposes Attack-Move, Patrol, Hold Position, and Stop"):
    val empty: GameState = GameState.initial(
      1L,
      Vector(PlayerState(player1, minerals = 100, gas = 0, supplyUsed = 0, supplyCap = 20, buildingCount = 0)),
    )
    val (state, _) = Simulation.step(
      empty,
      Vector(PlayerCommand(Tick.Zero, player1, CommandPayload.SpawnUnit(marineKind, Vec2.fromInts(6, 6)))),
      rules,
    )
    val (header, btns) = CommandCard.buttonsFor(state, rules, player1, Set(EntityId(1)), None)
    assertEquals(header, "Squad (1)")
    assertEquals(
      btns.map(b => (b.hotkey, b.action)),
      Vector(
        (UiKey.A, CardAction.ArmAttackMove),
        (UiKey.P, CardAction.ArmPatrol),
        (UiKey.H, CardAction.HoldPositionSelected),
        (UiKey.S, CardAction.StopSelected),
      ),
    )

  test("mixed selection of combat units + worker + barracks prioritizes Squad Attack-Move card"):
    val empty: GameState = GameState.initial(
      1L,
      Vector(PlayerState(player1, minerals = 200, gas = 0, supplyUsed = 0, supplyCap = 20, buildingCount = 0)),
    )
    val (state, _) = Simulation.step(
      empty,
      Vector(
        PlayerCommand(Tick.Zero, player1, CommandPayload.SpawnUnit(marineKind, Vec2.fromInts(6, 6))),
        PlayerCommand(Tick.Zero, player1, CommandPayload.SpawnUnit(workerKind, Vec2.fromInts(7, 6))),
        PlayerCommand(Tick.Zero, player1, CommandPayload.SpawnUnit(barracksKind, Vec2.fromInts(10, 10))),
      ),
      rules,
    )
    val (header, btns) = CommandCard.buttonsFor(state, rules, player1, Set(EntityId(1), EntityId(2), EntityId(3)), None)
    assertEquals(header, "Squad (3)")
    assert(btns.exists(b => b.hotkey == UiKey.A && b.action == CardAction.ArmAttackMove))

  test("C still returns cargo when combat units are selected too, and only orders the player's own workers"):
    val player2: PlayerId = PlayerId(2)
    val empty: GameState =
      GameState.initial(1L, Vector(player1, player2).map(PlayerState(_, 200, 0, 0, 20, 0)))
    def spawn(owner: PlayerId, kind: UnitKindId, x: Int): PlayerCommand =
      PlayerCommand(Tick.Zero, owner, CommandPayload.SpawnUnit(kind, Vec2.fromInts(x, 6)))
    end spawn
    val spawns: Vector[PlayerCommand] = Vector(
      spawn(player1, marineKind, 4),
      spawn(player1, workerKind, 6),
      spawn(player1, workerKind, 8),
      spawn(player2, workerKind, 10),
    )
    val (spawned, _) = Simulation.step(empty, spawns, rules)
    val state: GameState = spawned.copy(cargo = spawned.cargo.updated(2, Cargo(ResourceKind.Minerals, 5)))
    val selected: Set[EntityId] = Vector(1, 2, 3, 4).map(EntityId(_)).toSet

    val (header, btns) = CommandCard.buttonsFor(state, rules, player1, selected, None)
    assertEquals(header, "Squad (3)")
    assert(!btns.exists(_.hotkey == UiKey.C))
    assertEquals(CommandCard.actionWithoutButton(UiKey.C), Some(CardAction.ReturnCargoSelected))
    assertEquals(CommandCard.ownedWorkers(state, player1, selected), Vector(EntityId(2), EntityId(3)))

  test("unit order hotkeys work without a card button, and other keys do nothing"):
    assertEquals(
      Vector(UiKey.A, UiKey.P, UiKey.H, UiKey.S, UiKey.C).flatMap(CommandCard.actionWithoutButton),
      Vector(
        CardAction.ArmAttackMove,
        CardAction.ArmPatrol,
        CardAction.HoldPositionSelected,
        CardAction.StopSelected,
        CardAction.ReturnCargoSelected,
      ),
    )
    Vector(UiKey.Q, UiKey.T, UiKey.Escape, UiKey.Digit1).foreach: key =>
      assertEquals(CommandCard.actionWithoutButton(key), None)

  test("a producer with queued units shows an ESC Cancel button targeting the last queue slot"):
    val empty: GameState = GameState.initial(
      1L,
      Vector(PlayerState(player1, minerals = 100, gas = 0, supplyUsed = 0, supplyCap = 20, buildingCount = 0)),
    )
    val (withBarracks, _) = Simulation.step(
      empty,
      Vector(PlayerCommand(Tick.Zero, player1, CommandPayload.SpawnUnit(barracksKind, Vec2.fromInts(10, 10)))),
      rules,
    )
    val barracksId: EntityId = EntityId(1)
    val (_, idleBtns) = CommandCard.buttonsFor(withBarracks, rules, player1, Set(barracksId), None)
    assert(!idleBtns.exists(_.hotkey == UiKey.Escape), "No Cancel button while the queue is empty")

    val train: PlayerCommand =
      PlayerCommand(withBarracks.tick, player1, CommandPayload.TrainUnit(barracksId, marineKind))
    val (training, _) = Simulation.step(withBarracks, Vector(train, train), rules)
    val (_, btns) = CommandCard.buttonsFor(training, rules, player1, Set(barracksId), None)
    val cancelBtn: CardButton = btns.find(_.hotkey == UiKey.Escape).getOrElse(fail("Expected a Cancel button"))
    assertEquals(cancelBtn.title, "Cancel")
    assert(cancelBtn.enabled)
    assertEquals(cancelBtn.action, CardAction.CancelProduction(barracksId, 1))

  test("a building under construction shows an ESC Cancel button with its 80% refund"):
    val empty: GameState = GameState.initial(
      1L,
      Vector(PlayerState(player1, minerals = 150, gas = 0, supplyUsed = 0, supplyCap = 20, buildingCount = 0)),
    )
    val workerId: EntityId = EntityId(1)
    val barracksId: EntityId = EntityId(2)
    val nextToSite: Vec2 = Vec2(Fixed.fromInt(9) + Fixed.Half, Fixed.fromInt(11))
    val (withWorker, _) = Simulation.step(
      empty,
      Vector(PlayerCommand(Tick.Zero, player1, CommandPayload.SpawnUnit(workerKind, nextToSite))),
      rules,
    )
    val place: CommandPayload = CommandPayload.PlaceBuilding(workerId, barracksKind, TileCoord(10, 10), queued = false)
    val (building, _) = Simulation.step(withWorker, Vector(PlayerCommand(withWorker.tick, player1, place)), rules)

    val (header, btns) = CommandCard.buttonsFor(building, rules, player1, Set(barracksId), None)
    assertEquals(header, "Barracks (Building...)")
    assertEquals(btns.map(_.action), Vector(CardAction.CancelConstruction(barracksId)))
    assertEquals(btns.map(_.hotkey), Vector(UiKey.Escape))
    assertEquals(btns.map(_.costLabel), Vector("+120M"))
    assert(btns.forall(_.enabled))

    // Its builder can only be halted, which pauses the building.
    val (workerHeader, workerBtns) = CommandCard.buttonsFor(building, rules, player1, Set(workerId), None)
    assertEquals(workerHeader, "Worker (Constructing)")
    assertEquals(workerBtns.map(b => (b.hotkey, b.action)), Vector((UiKey.T, CardAction.HaltConstructionSelected)))
    assertEquals(CommandCard.builderFor(building, player1, Set(workerId), queued = false), None)
    assertEquals(CommandCard.builderFor(building, player1, Set(workerId), queued = true), Some(workerId))

    val halt: CommandPayload = CommandPayload.HaltConstruction(Vector(workerId))
    val (halted, _) = Simulation.step(building, Vector(PlayerCommand(building.tick, player1, halt)), rules)
    val (paused, _) = Simulation.step(halted, Vector.empty, rules)
    assertEquals(CommandCard.buttonsFor(paused, rules, player1, Set(barracksId), None)._1, "Barracks (Paused)")
    assertEquals(CommandCard.buttonsFor(paused, rules, player1, Set(workerId), None)._1, "Worker (Build)")

  test("a new building goes to the selected worker with the fewest buildings to put up"):
    val empty: GameState = GameState.initial(1L, Vector(PlayerState(player1, 500, 0, 0, 20, 0)))
    val spawns: Vector[PlayerCommand] = Vector(4, 6).map: x =>
      PlayerCommand(Tick.Zero, player1, CommandPayload.SpawnUnit(workerKind, Vec2.fromInts(x, 4)))
    val (idle, _) = Simulation.step(empty, spawns, rules)
    val both: Set[EntityId] = Set(EntityId(1), EntityId(2))
    assertEquals(CommandCard.builderFor(idle, player1, both, queued = false), Some(EntityId(1)))
    val place: CommandPayload = CommandPayload.PlaceBuilding(EntityId(1), depotKind, TileCoord(16, 16), queued = false)
    val (oneBusy, _) = Simulation.step(idle, Vector(PlayerCommand(idle.tick, player1, place)), rules)
    assertEquals(CommandCard.builderFor(oneBusy, player1, both, queued = false), Some(EntityId(2)))

  test("a Skirmish80x56 worker can build every building, each with its own hotkey and a visible button"):
    val initial: GameState = Skirmish80x56.buildInitialState(Skirmish80x56.DefaultSeed)
    val workerId: Int = initial.entities
      .collectFirst { case (id, base) if base.owner == Skirmish80x56.Player1 && base.spec.isWorker => id }
      .get
    val loaded: GameState = initial.copy(cargo = initial.cargo.updated(workerId, Cargo(ResourceKind.Gas, 5)))
    val (_, btns) =
      CommandCard.buttonsFor(loaded, Skirmish80x56.rules, Skirmish80x56.Player1, Set(EntityId(workerId)), None)
    val buildable: Set[Int] =
      btns.map(_.action).collect { case CardAction.EnterBuildMode(kind) => kind.value }.toSet
    assertEquals(buildable, Skirmish80x56.rules.unitSpecs.filter((_, spec) => spec.isBuilding).keySet.toSet)
    assert(btns.size <= CommandCard.Columns * CommandCard.Rows)
    assertEquals(btns.map(_.hotkey.tag).distinct.size, btns.size)

  test("a refinery snaps to a geyser near the cursor, and other buildings follow the cursor"):
    val state: GameState = Skirmish80x56.buildInitialState(Skirmish80x56.DefaultSeed)
    val refinery: UnitSpec = Skirmish80x56.rules.specOf(UnitKinds.Refinery).get
    val barracks: UnitSpec = Skirmish80x56.rules.specOf(UnitKinds.Barracks).get
    // Player 1's northern geyser is centered on (5.5, 22.5)
    assertEquals(CommandCard.placementAnchor(state, refinery, 5.5, 22.5), TileCoord(4, 21))
    assertEquals(CommandCard.placementAnchor(state, refinery, 7.2, 21.1), TileCoord(4, 21))
    assertEquals(CommandCard.placementAnchor(state, refinery, 15.5, 22.5), TileCoord(14, 21))
    assertEquals(CommandCard.placementAnchor(state, barracks, 7.2, 21.1), TileCoord(6, 20))

end CommandCardSuite
