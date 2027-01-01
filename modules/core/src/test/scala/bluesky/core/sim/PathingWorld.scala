package bluesky.core.sim

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.*
import bluesky.core.world.{ FlowField, StaticMap, Tile }

/** Maps, units and helpers for tests of how units get around while buildings go up and down. */
object PathingWorld:
  inline val Width = 48
  inline val Height = 32
  private inline val Seed = 99L
  private inline val Sight = 8

  val player1: PlayerId = PlayerId(1)
  val player2: PlayerId = PlayerId(2)
  val marineKind: UnitKindId = UnitKindId(1)
  val workerKind: UnitKindId = UnitKindId(2)
  val tankKind: UnitKindId = UnitKindId(3)
  val scoutKind: UnitKindId = UnitKindId(4)
  val flyerKind: UnitKindId = UnitKindId(5)
  val blindKind: UnitKindId = UnitKindId(6)
  val soldierKind: UnitKindId = UnitKindId(7)
  val blindFlyerKind: UnitKindId = UnitKindId(8)
  val depotKind: UnitKindId = UnitKindId(20)
  val barracksKind: UnitKindId = UnitKindId(21)
  val baseKind: UnitKindId = UnitKindId(22)

  // The sight range has to be given here: `UnitSpec.copy` does not update the precomputed `sightMask`.
  private def unit(kind: UnitKindId, name: String, speed: Int, radius: Fixed, sight: Int = Sight): UnitSpec =
    UnitSpec(
      kind = kind,
      name = name,
      maxHp = Fixed.fromInt(50),
      moveSpeed = Fixed.fromInt(speed),
      radius = radius,
      supplyCost = 1,
      layer = MovementLayer.Ground,
      sightRange = Fixed.fromInt(sight),
    )
  end unit

  private def building(kind: UnitKindId, name: String, footprint: Int): UnitSpec =
    UnitSpec(
      kind = kind,
      name = name,
      maxHp = Fixed.fromInt(100),
      moveSpeed = Fixed.Zero,
      radius = Fixed.fromRatio(footprint.toLong, 2L),
      supplyCost = 0,
      layer = MovementLayer.Ground,
      mineralCost = 50,
      buildTicks = 300,
      footprintTiles = footprint,
      sightRange = Fixed.fromInt(3),
    )
  end building

  private val marine: UnitSpec = unit(marineKind, "Marine", speed = 4, radius = Fixed.fromRatio(3L, 8L))

  val specs: Vector[UnitSpec] = Vector(
    marine,
    unit(workerKind, "Worker", speed = 4, radius = Fixed.fromRatio(1L, 3L)).copy(isWorker = true),
    unit(tankKind, "Tank", speed = 3, radius = Fixed.fromRatio(3L, 4L)),
    unit(scoutKind, "Scout", speed = 9, radius = Fixed.fromRatio(1L, 4L)),
    unit(flyerKind, "Flyer", speed = 6, radius = Fixed.Half).copy(layer = MovementLayer.Air),
    unit(blindKind, "Blind", speed = 4, radius = Fixed.fromRatio(3L, 8L), sight = 0),
    unit(blindFlyerKind, "Blind Flyer", speed = 6, radius = Fixed.Half, sight = 0).copy(layer = MovementLayer.Air),
    marine.copy(
      kind = soldierKind,
      name = "Soldier",
      weapon = Some(WeaponSpec(damage = Fixed.fromInt(10), range = Fixed.fromInt(5), cooldownTicks = 5)),
    ),
    building(depotKind, "Depot", footprint = 2),
    building(barracksKind, "Barracks", footprint = 3),
    building(baseKind, "Base", footprint = 4).copy(isDropoff = true),
  )

  /** Every kind of ground unit without a weapon: ordinary, small, wide, fast, and one that sees nothing at all. */
  val groundKinds: Vector[UnitKindId] = Vector(marineKind, workerKind, tankKind, scoutKind, blindKind)

  def nameOf(kind: UnitKindId): String = specs.find(_.kind == kind).get.name

  /** Two halves separated by a wall with a gap in the north and one in the south. A depot fills a gap exactly. From
    * `West` to `East` the way through the north is shorter.
    */
  val NorthGap: Vec2 = Vec2.fromInts(25, 7)
  val SouthGap: Vec2 = Vec2.fromInts(25, 25)
  val West: Vec2 = Vec2(Fixed.fromRatio(17L, 2L), Fixed.fromRatio(29L, 2L))
  val East: Vec2 = Vec2(Fixed.fromRatio(81L, 2L), Fixed.fromRatio(29L, 2L))

  private def isGapRow(y: Int): Boolean = y == 6 || y == 7 || y == 24 || y == 25

  val wallMap: StaticMap = StaticMap.fromBuilder(Width, Height): (x, y) =>
    if (x == 24 || x == 25) && !isGapRow(y) then Tile.Wall else Tile.Open

  /** The east half is high ground. A ramp leads up in the north and another one in the south. */
  val rampMap: StaticMap = StaticMap.fromBuilder(Width, Height): (x, y) =>
    if x > 24 then Tile.openAt(1)
    else if x < 22 then Tile.openAt(0)
    else if isGapRow(y) then Tile.rampAt(0)
    else Tile.wallAt(1)

  /** Fills the upper end of the north ramp, where units on the ramp cannot see it. */
  val NorthRampTop: Vec2 = Vec2.fromInts(26, 7)
  val SouthRampTop: Vec2 = Vec2.fromInts(26, 25)

  val openMap: StaticMap = StaticMap.open(Width, Height)

  def rulesOn(map: StaticMap): GameRules = GameRules.fromSpecs(specs, map)

  private val HomeOf1: Vec2 = Vec2.fromInts(3, 29)
  private val HomeOf2: Vec2 = Vec2.fromInts(45, 3)
  val FirstUnit: EntityId = EntityId(3)

  /** A battle at a certain tick. The changing methods return a new one, so one battle can go on in different ways. */
  final case class World(state: GameState, rules: GameRules, events: Vector[GameEvent]):

    /** Adds units or buildings, and lets the players see them. New entities get ascending ids. */
    def spawn(owner: PlayerId, kind: UnitKindId, at: Vec2*): World =
      reduce(at.toVector.map(WorldDelta.SpawnEntity(kind, owner, _))*)
    end spawn

    def reduce(deltas: WorldDelta*): World =
      copy(state = Reducer.applyDeltas(state, deltas.toVector, rules)._1).look
    end reduce

    /** Changes the world without letting anybody look. */
    def secretly(deltas: WorldDelta*): World =
      copy(state = Reducer.applyDeltas(state, deltas.toVector, rules)._1)
    end secretly

    def destroy(ids: EntityId*): World = reduce(ids.map(WorldDelta.DestroyEntity(_))*)

    def look: World =
      val (spatial, _) = SpatialPhase.run(state, rules)
      val (withGrid, _) = Reducer.applyDeltas(state, spatial, rules)
      val (vision, _) = VisionPhase.run(withGrid, rules)
      copy(state = Reducer.applyDeltas(withGrid, vision, rules)._1)
    end look

    def command(owner: PlayerId, payloads: CommandPayload*): World =
      val (next, emitted) =
        Simulation.step(state, payloads.toVector.map(PlayerCommand(state.tick, owner, _)), rules)
      World(next, rules, events ++ emitted)
    end command

    def order(order: UnitOrder, units: EntityId*): World =
      command(player1, CommandPayload.IssueOrder(units.toVector, order, queued = false))
    end order

    def queue(order: UnitOrder, units: EntityId*): World =
      command(player1, CommandPayload.IssueOrder(units.toVector, order, queued = true))
    end queue

    def step: World = command(player1)

    def run(ticks: Int): World = (0 until ticks).foldLeft(this)((world, _) => world.step)

    /** This world and the ones of the next `ticks` ticks. */
    def history(ticks: Int): Vector[World] = Vector.iterate(this, ticks + 1)(_.step)

    /** The first world from here on that satisfies `p`. */
    def runUntil(maxTicks: Int, what: String)(p: World => Boolean): World =
      Iterator
        .iterate(this)(_.step)
        .take(maxTicks + 1)
        .find(p)
        .getOrElse(throw AssertionError(s"Not within $maxTicks ticks: $what"))
    end runUntil

    def has(id: EntityId): Boolean = state.entities.contains(id.value)
    def pos(id: EntityId): Vec2 = state.entities(id.value).transform.position
    def lastId: EntityId = EntityId(state.nextEntityId.value - 1)
    def isIdle(id: EntityId): Boolean = state.orders(id.value).isEmpty
    def isAt(id: EntityId, target: Vec2): Boolean = pos(id).distanceTo(target) <= Fixed.One

    def remembers(id: EntityId, player: PlayerId = player1): Boolean =
      state.rememberedBuildings.get(player.value).exists(_.contains(id.value))
    end remembers

    def sees(at: Vec2, player: PlayerId = player1): Boolean = state.fogOfWar(player.value).isPositionVisible(at)

    /** How far the way of `id` to `target` still is, as far as its player knows. */
    def knownDistance(id: EntityId, target: Vec2): Int =
      val owner: PlayerId = state.entities(id.value).owner
      FlowField
        .compute(rules.map, PlayerKnowledge.blockedTiles(state, rules.map, owner), rules.map.worldToTile(target))
        .distanceAt(rules.map.worldToTile(pos(id)))
    end knownDistance

    /** Whether the unit overlaps no wall and no building, known or not. */
    def isClear(id: EntityId): Boolean =
      val transform: Transform = state.entities(id.value).transform
      MovementPhase.canOccupy(transform.position, transform.radius, rules.map, state.dynamicBlocked)
    end isClear
  end World

  /** A base of each player in opposite corners, out of sight of everything. The next entity is `FirstUnit`. */
  def start(map: StaticMap): World =
    val players: Vector[PlayerState] =
      Vector(PlayerState(player1, 1000, 0, 0, 200, 0), PlayerState(player2, 1000, 0, 0, 200, 0))
    World(GameState.initial(Seed, players), rulesOn(map), Vector.empty)
      .spawn(player1, baseKind, HomeOf1)
      .spawn(player2, baseKind, HomeOf2)
  end start

  def moveTo(target: Vec2): UnitOrder = UnitOrder.MoveTo(target)

  /** Whether the unit went through the gap around `gap` at some point. */
  def passed(history: Vector[World], id: EntityId, gap: Vec2): Boolean =
    history.exists(world => (world.pos(id) - gap).x.abs <= Fixed.One && (world.pos(id) - gap).y.abs <= Fixed.One)
  end passed

end PathingWorld
