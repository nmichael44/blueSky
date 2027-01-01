package bluesky.core.sim

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.*
import bluesky.core.world.{ FlowField, StaticMap, Tile, VisionGrid }
import munit.ScalaCheckSuite
import org.scalacheck.{ Gen, Prop, Test }
import scala.collection.immutable.{ BitSet, IntMap }
import scala.util.Random

/** The rules of `PathingSuite` on random maps, with random buildings going up and down at random times. */
final class PathingPropertySuite extends ScalaCheckSuite:
  import PathingWorld.*

  private inline val Runs = 40
  private inline val Attempts = 200
  private inline val StepRoundingToleranceRaw = 4L
  private val RegressionStepSeeds: Vector[Long] = Vector(-4202897048686762L, -8469348352563271845L)

  override def scalaCheckTestParameters: Test.Parameters =
    super.scalaCheckTestParameters.withMinSuccessfulTests(Runs)
  end scalaCheckTestParameters

  private val seeds: Gen[Long] = Gen.long

  /** Random pieces of wall that leave the bases in the corners alone. */
  private def randomMap(random: Random): StaticMap =
    val walls: Vector[(Int, Int, Int, Int)] = Vector.fill(10):
      val isWide: Boolean = random.nextBoolean()
      val length: Int = 3 + random.nextInt(9)
      val (w, h) = if isWide then (length, 1 + random.nextInt(2)) else (1 + random.nextInt(2), length)
      (7 + random.nextInt(Width - 14 - w), 1 + random.nextInt(Height - 2 - h), w, h)
    StaticMap.fromBuilder(Width, Height): (x, y) =>
      if walls.exists((wx, wy, w, h) => x >= wx && x < wx + w && y >= wy && y < wy + h) then Tile.Wall else Tile.Open
  end randomMap

  /** A random tile center with free ground for 1 tile around it. */
  private def randomSpot(world: World, random: Random): Vec2 =
    Iterator
      .continually(TileCoord(2 + random.nextInt(Width - 4), 2 + random.nextInt(Height - 4)))
      .map(world.rules.map.tileCenter)
      .take(10_000)
      .find(spot => MovementPhase.canOccupy(spot, Fixed.One, world.rules.map, world.state.dynamicBlocked))
      .get
  end randomSpot

  private def isBuilding(world: World, id: Int): Boolean = world.state.entities.get(id).exists(_.spec.isBuilding)

  private def tilesOf(base: EntityBase, map: StaticMap): Set[Int] =
    val half: Double = base.spec.footprintTiles / 2.0
    val left: Int = math.round(base.transform.position.x.toDouble - half).toInt
    val top: Int = math.round(base.transform.position.y.toDouble - half).toInt
    (for
      x <- left until left + base.spec.footprintTiles
      y <- top until top + base.spec.footprintTiles
    yield map.indexOf(x, y)).toSet
  end tilesOf

  /** A place for a random building that is free, clear of all units, and not known to player 1 when `isSecret`. */
  private def randomBuilding(world: World, random: Random, isSecret: Boolean): Option[(UnitKindId, Vec2)] =
    Iterator
      .continually:
        val kind: UnitKindId = Vector(depotKind, barracksKind)(random.nextInt(2))
        val spec: UnitSpec = world.rules.specOf(kind).get
        val anchor: TileCoord = TileCoord(random.nextInt(Width), random.nextInt(Height))
        (spec, anchor)
      .take(Attempts)
      .find: (spec, anchor) =>
        val center: Vec2 = Reducer.footprintCenter(anchor, spec.footprintTiles)
        val isClearOfUnits: Boolean = world.state.entities.valuesIterator.forall: base =>
          base.spec.isBuilding || base.transform.position.distanceTo(center) > Fixed.fromInt(4)
        Placement.canPlace(world.state, world.rules.map, spec, anchor) && isClearOfUnits &&
        (!isSecret || !world.sees(center))
      .map((spec, anchor) => (spec.kind, Reducer.footprintCenter(anchor, spec.footprintTiles)))
  end randomBuilding

  /** Some buildings of player 2, and units of player 1 on their way. */
  private def randomBattle(random: Random, units: Int, buildings: Int): (World, Vector[EntityId]) =
    val bare: World = start(randomMap(random))
    val army: World = (0 until units).foldLeft(bare): (world, _) =>
      world.spawn(player1, groundKinds(random.nextInt(groundKinds.size)), randomSpot(world, random))
    val ids: Vector[EntityId] = Vector.tabulate(units)(i => EntityId(FirstUnit.value + i))
    val built: World = (0 until buildings).foldLeft(army): (world, _) =>
      randomBuilding(world, random, isSecret = false).fold(world)((kind, at) => world.spawn(player2, kind, at))
    val ordered: World =
      ids.foldLeft(built)((world, id) => world.order(moveTo(randomSpot(world, random)), id))
    (ordered, ids)
  end randomBattle

  private def positions(world: World, ids: Vector[EntityId]): Vector[Vec2] = ids.map(world.pos)

  property("a building that goes up unseen changes no step of anybody until it is discovered"):
    Prop.forAll(seeds): seed =>
      val random: Random = Random(seed)
      val (battle, ids) = randomBattle(random, units = 4, buildings = 3)
      val before: World = battle.run(random.nextInt(60))
      randomBuilding(before, random, isSecret = true).foreach: (kind, at) =>
        val secret: World = before.spawn(player2, kind, at)
        val building: EntityId = secret.lastId
        val withIt: Vector[World] = secret.history(200)
        val known: Int = withIt.indexWhere(_.remembers(building))
        val ticks: Int = if known < 0 then withIt.size else known + 1
        withIt.zip(before.history(200)).take(ticks).foreach: (a, b) =>
          assertEquals(positions(a, ids), positions(b, ids), s"seed $seed: secret given away")
      Prop.passed

  property("a remembered building that is destroyed unseen changes no step until its place is seen"):
    Prop.forAll(seeds): seed =>
      val random: Random = Random(seed)
      val (battle, ids) = randomBattle(random, units = 4, buildings = 8)
      val before: World = battle.run(40 + random.nextInt(100))
      val inFog: Vector[Int] =
        PlayerKnowledge.buildingsInFog(before.state, player1).keysIterator.toVector
      inFog.headOption.map(EntityId(_)).foreach: building =>
        val secret: World = before.destroy(building)
        if secret.remembers(building) then
          val withoutIt: Vector[World] = secret.history(200)
          val known: Int = withoutIt.indexWhere(!_.remembers(building))
          val ticks: Int = if known < 0 then withoutIt.size else known + 1
          withoutIt.zip(before.history(200)).take(ticks).foreach: (a, b) =>
            assertEquals(positions(a, ids), positions(b, ids), s"seed $seed: secret given away")
      Prop.passed

  property("a unit reaches every goal that there is a way to, whatever buildings it discovers"):
    Prop.forAll(seeds): seed =>
      val random: Random = Random(seed)
      val bare: World = start(randomMap(random))
      val kind: UnitKindId = Vector(marineKind, workerKind, scoutKind, blindKind)(random.nextInt(4))
      val alone: World = bare.spawn(player1, kind, randomSpot(bare, random))
      val world: World = (0 until 20).foldLeft(alone): (acc, _) =>
        randomBuilding(acc, random, isSecret = false).fold(acc)((building, at) => acc.spawn(player2, building, at))
      val target: Vec2 = randomSpot(world, random)
      val map: StaticMap = world.rules.map
      val hasWay: Boolean = FlowField
        .compute(map, world.state.dynamicBlocked, map.worldToTile(target))
        .isReachable(map.worldToTile(world.pos(FirstUnit)))
      if hasWay then
        val end: World = world.order(moveTo(target), FirstUnit).run(1200)
        assert(
          end.isAt(FirstUnit, target) && end.isIdle(FirstUnit),
          s"seed $seed: ${nameOf(kind)} at ${end.pos(FirstUnit)} instead of $target",
        )
      Prop.passed

  /** Lets both players build, destroy and move at random for `ticks` ticks. */
  private def chaos(seed: Long, ticks: Int, dropCaches: Boolean)(check: (World, World) => Unit): World =
    val random: Random = Random(seed)
    val (battle, ids) = randomBattle(random, units = 6, buildings = 6)
    (0 until ticks).foldLeft(battle): (world, tick) =>
      val changed: World =
        if tick % 8 != 0 then world
        else
          random.nextInt(4) match
            case 0 =>
              randomBuilding(world, random, isSecret = false)
                .fold(world)((kind, at) => world.secretly(WorldDelta.SpawnEntity(kind, player2, at)))
            case 1 =>
              randomBuilding(world, random, isSecret = false)
                .fold(world)((kind, at) => world.secretly(WorldDelta.SpawnEntity(kind, player1, at)))
            case 2 =>
              // The first two buildings are the bases, which keep the battle going.
              val targets: Vector[Int] =
                world.state.entities.keysIterator.filter(id => id > 2 && isBuilding(world, id)).toVector
              if targets.isEmpty then world
              else world.secretly(WorldDelta.DestroyEntity(EntityId(targets(random.nextInt(targets.size)))))
            case _ =>
              world.order(moveTo(randomSpot(world, random)), ids(random.nextInt(ids.size)))
      val ready: World =
        if dropCaches then changed.copy(state = changed.state.copy(flowFieldCaches = IntMap.empty)) else changed
      val next: World = ready.step
      check(changed, next)
      next
  end chaos

  property("what players remember and believe to be blocked always follows from what they have seen"):
    Prop.forAll(seeds): seed =>
      chaos(seed, 200, dropCaches = false): (_, next) =>
        val state: GameState = next.state
        val map: StaticMap = next.rules.map
        val standing: Map[Int, Vector[EntityId]] =
          state.entities.toVector
            .filter((_, base) => base.spec.isBuilding)
            .groupMap((_, base) => base.owner.value)((id, _) => EntityId(id))
        assertEquals(state.buildings.toMap, standing, s"seed $seed: the listed buildings")
        Vector(player1, player2).foreach: player =>
          val vision: VisionGrid = state.fogOfWar(player.value)
          val memory: IntMap[RememberedBuilding] = state.rememberedBuildings(player.value)
          val (inSight, inFog) =
            state.entities
              .filter((_, base) => base.spec.isBuilding && base.owner != player)
              .partition((_, base) => vision.isPositionVisible(base.transform.position))
          inSight.foreach: (id, base) =>
            assertEquals(memory.get(id).map(_.base), Some(base), s"seed $seed: $id is in sight")
          memory.foreach: (id, remembered) =>
            assert(remembered.base.owner != player, s"seed $seed: remembers its own $id")
            if !state.entities.contains(id) then
              val seenTiles: Set[Int] = tilesOf(remembered.base, map).filter: tile =>
                vision.isVisible(tile % Width, tile / Width)
              assertEquals(seenTiles, Set.empty[Int], s"seed $seed: $id is gone, and its ground is in sight")
          val own: Iterator[EntityBase] =
            state.entities.valuesIterator.filter(base => base.spec.isBuilding && base.owner == player)
          val fromMemory: Iterator[EntityBase] =
            memory.valuesIterator.map(_.base).filter(base => !vision.isPositionVisible(base.transform.position))
          val expected: Set[Int] = (own ++ inSight.valuesIterator ++ fromMemory).flatMap(tilesOf(_, map)).toSet
          assertEquals(
            PlayerKnowledge.blockedTiles(state, map, player),
            BitSet.fromSpecific(expected),
            s"seed $seed: $player, unseen: ${inFog.keySet -- memory.keySet}",
          )
      Prop.passed

  private def assertNoStepJumpOrWallEntry(seed: Long): Unit =
    val tolerance: Fixed = Fixed.fromRaw(StepRoundingToleranceRaw)
    chaos(seed, 200, dropCaches = false): (before, next) =>
      next.state.entities.foreach: (rawId, base) =>
        val id: EntityId = EntityId(rawId)
        if !base.spec.isBuilding && before.has(id) then
          val step: Fixed = base.transform.position.distanceTo(before.pos(id))
          assert(
            step <= base.spec.maxStepPerTick + tolerance,
            s"seed $seed: $id jumped $step (max ${base.spec.maxStepPerTick})",
          )
          if before.isClear(id) then assert(next.isClear(id), s"seed $seed: $id walked into something")
  end assertNoStepJumpOrWallEntry

  test("seeds that previously caused a pushed unit to step too far stay within maxStepPerTick"):
    RegressionStepSeeds.foreach(assertNoStepJumpOrWallEntry)

  property("no unit ever walks into a wall or building, or jumps"):
    Prop.forAll(seeds): seed =>
      assertNoStepJumpOrWallEntry(seed)
      Prop.passed

  property("battles replay bit-identically, with and without cached flow fields"):
    Prop.forAll(seeds): seed =>
      val first: World = chaos(seed, 150, dropCaches = false)((_, _) => ())
      val again: World = chaos(seed, 150, dropCaches = false)((_, _) => ())
      val uncached: World = chaos(seed, 150, dropCaches = true)((_, _) => ())
      assertEquals(again.state, first.state)
      assertEquals(again.events, first.events)
      assertEquals(StateHash.compute(uncached.state), StateHash.compute(first.state))
      Prop.passed

end PathingPropertySuite
