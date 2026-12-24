package bluesky.ui

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.*
import bluesky.core.scenario.Skirmish80x56
import bluesky.core.sim.{ GameEvent, Reducer, WorldDelta }
import bluesky.engine.NetworkStatus
import munit.FunSuite
import scala.collection.mutable

final class VoiceDirectorSuite extends FunSuite:
  private inline val Second = 1_000_000_000L

  private val me: PlayerId = PlayerId(1)
  private val enemy: PlayerId = PlayerId(2)
  private val someId: EntityId = EntityId(7)
  private val here: Vec2 = Vec2.fromInts(20, 20)
  private val farAway: Vec2 = Vec2.fromInts(60, 40)

  private final class Listener:
    private val heard = mutable.ArrayBuffer.empty[VoiceLine]
    val director: VoiceDirector = VoiceDirector(me, line => heard += line)

    def event(event: GameEvent, seconds: Long = 0L, onScreen: Boolean = false): Unit =
      director.onEvent(event, seconds * Second, _ => onScreen)
    end event

    /** What was said since the last call. */
    def lines: Vector[VoiceLine] =
      val result: Vector[VoiceLine] = heard.toVector
      heard.clear()
      result
    end lines
  end Listener

  private def hit(
    kind: UnitKindId,
    at: Vec2 = here,
    owner: PlayerId = me,
    attacker: PlayerId = enemy,
  ): GameEvent =
    GameEvent.EntityDamaged(someId, kind, owner, attacker, at)
  end hit

  /** An empty map with these units and buildings, whose ids count up from 1. */
  private def stateWith(spawns: (UnitKindId, PlayerId)*): GameState =
    val players: Vector[PlayerState] = Vector(me, enemy).map(PlayerState(_, 500, 500, 0, 50, 0))
    val deltas: Vector[WorldDelta] = spawns.toVector.zipWithIndex.map:
      case ((kind, owner), i) => WorldDelta.SpawnEntity(kind, owner, Vec2.fromInts(8 + 5 * i, 8))
    Reducer.applyDeltas(GameState.initial(1L, players), deltas, Skirmish80x56.rules)._1
  end stateWith

  private val marine: UnitVoice = VoiceLine.ofUnit(UnitKinds.Marine).get
  private val worker: UnitVoice = VoiceLine.ofUnit(UnitKinds.Worker).get

  test("a battle raises one alarm, and the more urgent one still sounds after the horn"):
    val listener: Listener = new Listener()
    listener.event(hit(UnitKinds.Marine))
    listener.event(hit(UnitKinds.Marine), seconds = 5L)
    assertEquals(listener.lines, Vector(VoiceLine.ArmyUnderAttack))
    listener.event(hit(UnitKinds.Worker), seconds = 6L)
    listener.event(hit(UnitKinds.Barracks), seconds = 7L)
    listener.event(hit(UnitKinds.Marine), seconds = 8L)
    assertEquals(listener.lines, Vector(VoiceLine.WorkersUnderAttack))

  test("another place, or the same one after a quiet time, is a new battle"):
    val listener: Listener = new Listener()
    listener.event(hit(UnitKinds.Marine))
    listener.event(hit(UnitKinds.Barracks, at = farAway), seconds = 1L)
    assertEquals(listener.lines, Vector(VoiceLine.ArmyUnderAttack, VoiceLine.BaseUnderAttack))
    listener.event(hit(UnitKinds.Marine), seconds = 10L)
    assertEquals(listener.lines, Vector.empty)
    listener.event(hit(UnitKinds.Marine), seconds = 21L)
    assertEquals(listener.lines, Vector(VoiceLine.ArmyUnderAttack))

  test("no alarm for friendly fire, for enemies, or for a fight on screen until the player looks away"):
    val listener: Listener = new Listener()
    listener.event(hit(UnitKinds.Marine, attacker = me))
    listener.event(hit(UnitKinds.Marine, owner = enemy, attacker = me))
    listener.event(hit(UnitKinds.Marine), onScreen = true)
    assertEquals(listener.lines, Vector.empty)
    listener.event(hit(UnitKinds.Marine), seconds = 1L)
    assertEquals(listener.lines, Vector(VoiceLine.ArmyUnderAttack))

  test("nothing is said about what enemies do"):
    val listener: Listener = new Listener()
    Vector(
      GameEvent.EntitySpawned(someId, UnitKinds.Marine, enemy, here),
      GameEvent.EntityDestroyed(someId, UnitKinds.Barracks, enemy, here),
      GameEvent.BuildingCompleted(someId, UnitKinds.Barracks, enemy),
      GameEvent.SupplyBlocked(enemy),
      GameEvent.InsufficientResources(enemy, ResourceKind.Gas),
      GameEvent.TechPrerequisiteMissing(enemy, UnitKinds.Barracks),
      GameEvent.PlacementBlocked(enemy, TileCoord(1, 1), refused = true),
      GameEvent.SiteUnreachable(enemy, TileCoord(1, 1), refused = false),
      GameEvent.ResourceDepleted(someId, ResourceKind.Gas, enemy, here),
    ).foreach(listener.event(_))
    assertEquals(listener.lines, Vector.empty)

  test("a lost building is announced, a cancelled one and a lost unit are not"):
    val listener: Listener = new Listener()
    listener.event(GameEvent.ConstructionCancelled(someId, UnitKinds.Barracks, me, 0, 0))
    listener.event(GameEvent.EntityDestroyed(someId, UnitKinds.Barracks, me, here))
    listener.event(GameEvent.EntityDestroyed(EntityId(8), UnitKinds.Marine, me, here))
    assertEquals(listener.lines, Vector.empty)
    listener.event(GameEvent.EntityDestroyed(EntityId(9), UnitKinds.Barracks, me, here))
    assertEquals(listener.lines, Vector(VoiceLine.BuildingLost))

  test("a refused building sounds different from one that fails later"):
    val listener: Listener = new Listener()
    val anchor: TileCoord = TileCoord(3, 3)
    listener.event(GameEvent.PlacementBlocked(me, anchor, refused = true))
    listener.event(GameEvent.SiteUnreachable(me, anchor, refused = true))
    assertEquals(listener.lines, Vector(VoiceLine.CannotBuildHere, VoiceLine.SiteUnreachable))
    listener.event(GameEvent.PlacementBlocked(me, anchor, refused = false))
    listener.event(GameEvent.SiteUnreachable(me, anchor, refused = false))
    assertEquals(listener.lines, Vector(VoiceLine.ConstructionFailed, VoiceLine.ConstructionFailed))

  test("a supply blockage is announced once, although its event repeats"):
    val listener: Listener = new Listener()
    (0L to 9L).foreach(second => listener.event(GameEvent.SupplyBlocked(me), second))
    assertEquals(listener.lines, Vector(VoiceLine.SupplyBlocked))
    listener.event(GameEvent.SupplyBlocked(me), seconds = 20L)
    assertEquals(listener.lines, Vector(VoiceLine.SupplyBlocked))

  test("used up minerals are announced once per mineral line"):
    val listener: Listener = new Listener()
    Vector(here, here + Vec2.fromInts(4, 2), farAway).foreach: position =>
      listener.event(GameEvent.ResourceDepleted(someId, ResourceKind.Minerals, me, position))
    assertEquals(listener.lines, Vector(VoiceLine.MineralsDepleted, VoiceLine.MineralsDepleted))

  test("after the match only the result is said"):
    val listener: Listener = new Listener()
    listener.event(GameEvent.MatchEnded(MatchOutcome.Won(enemy)))
    listener.event(hit(UnitKinds.Marine))
    listener.director.onNetwork(Some(NetworkStatus.Disconnected("bye")), isWaiting = false, 0L)
    assertEquals(listener.lines, Vector(VoiceLine.Defeat))

  test("network problems are announced when they start"):
    val listener: Listener = new Listener()
    val waiting: Option[NetworkStatus] = Some(NetworkStatus.WaitingForTurn(Tick(5L)))
    Vector(false, true, true, false, true).foreach(listener.director.onNetwork(waiting, _, 0L))
    assertEquals(listener.lines, Vector(VoiceLine.WaitingForPlayer))
    Vector.fill(3)(Some(NetworkStatus.Disconnected("cable"))).foreach: status =>
      listener.director.onNetwork(status, isWaiting = false, 0L)
    assertEquals(listener.lines, Vector(VoiceLine.ConnectionLost))

  test("one unit answers for a group, enemies and buildings do not"):
    val listener: Listener = new Listener()
    val state: GameState = stateWith(
      UnitKinds.Worker -> me,
      UnitKinds.Marine -> me,
      UnitKinds.ArtilleryTank -> enemy,
      UnitKinds.Barracks -> me,
    )
    val everything: Set[EntityId] = (1 to 4).map(EntityId(_)).toSet
    listener.director.onSelect(everything, state, 0L)
    listener.director.onOrder(OrderTone.Move, everything, state, queued = false)
    listener.director.onOrder(OrderTone.Attack, everything, state, queued = false)
    listener.director.onOrder(OrderTone.Work, everything, state, queued = false)
    listener.director.onOrder(OrderTone.Build, everything, state, queued = false)
    assertEquals(
      listener.lines,
      Vector(marine.select, marine.move, marine.attack, worker.move, VoiceLine.WorkerBuild),
    )
    listener.director.onSelect(Set(EntityId(4)), state, 0L)
    listener.director.onOrder(OrderTone.Move, Set(EntityId(3), EntityId(4)), state, queued = false)
    assertEquals(listener.lines, Vector.empty)

  test("a unit that is clicked over and over gets annoyed, and then calms down"):
    val listener: Listener = new Listener()
    val state: GameState = stateWith(UnitKinds.Marine -> me)
    val marineId: Set[EntityId] = Set(EntityId(1))
    (0 until 8).foreach(_ => listener.director.onSelect(marineId, state, 0L))
    assertEquals(
      listener.lines,
      Vector.fill(4)(marine.select) ++ Vector.fill(3)(marine.annoyed) :+ marine.select,
    )

  /** Worker 1 is building the depot 2. */
  private def construction(builder: Option[EntityId]): GameState =
    val state: GameState = stateWith(UnitKinds.Worker -> me, UnitKinds.SupplyDepot -> me)
    val site: ConstructionState = ConstructionState(10, 20, TileCoord(12, 7), builder)
    state.copy(
      underConstruction = state.underConstruction.updated(2, site),
      orders = state.orders.updated(1, OrderQueue(Vector(UnitOrder.Construct(EntityId(2))))),
    )
  end construction

  test("a worker that is building is too busy for other orders, except queued ones"):
    val listener: Listener = new Listener()
    val state: GameState = construction(builder = Some(EntityId(1)))
    listener.director.onOrder(OrderTone.Move, Set(EntityId(1)), state, queued = false)
    listener.director.onOrder(OrderTone.Move, Set(EntityId(1)), state, queued = true)
    assertEquals(listener.lines, Vector(VoiceLine.WorkerBusy, worker.move))

  test("a building that stops because its worker was killed is announced, one that was halted is not"):
    val working: GameState = construction(builder = Some(EntityId(1)))
    val halted: GameState = construction(builder = None)
    val killed: GameState = halted.copy(entities = halted.entities - 1)
    Vector(halted -> Vector.empty, killed -> Vector(VoiceLine.ConstructionPaused)).foreach: (after, expected) =>
      val listener: Listener = new Listener()
      Vector(working, after, after).foreach(listener.director.onState)
      assertEquals(listener.lines, expected)

  test("workers without any minerals left are announced once"):
    val idle: GameState = stateWith(UnitKinds.Worker -> me)
    val harvester: HarvesterState = HarvesterState(EntityId(9), None, HarvestStage.MovingToResource, 0)
    val harvesting: GameState = idle.copy(harvesters = idle.harvesters.updated(1, harvester))
    val listener: Listener = new Listener()
    Vector(harvesting, idle, harvesting, idle).foreach(listener.director.onState)
    assertEquals(listener.lines, Vector(VoiceLine.WorkersIdle))

  test("a splash of a player's own tank reports who fired it"):
    val state: GameState = stateWith(UnitKinds.Marine -> me)
    val (_, events) =
      Reducer.applyDeltas(state, Vector(WorldDelta.DealDamage(EntityId(1), Fixed.One, me)), Skirmish80x56.rules)
    val listener: Listener = new Listener()
    assertEquals(events.map(_.tag), Vector(GameEvent.EntityDamagedTag))
    events.foreach(listener.event(_))
    assertEquals(listener.lines, Vector.empty)

end VoiceDirectorSuite
