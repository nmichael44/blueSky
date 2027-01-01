package bluesky.core.sim

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.*
import bluesky.core.world.{ Footprint, StaticMap, Tile }
import munit.{ FunSuite, Location }

/** Units find their way by what their player knows: around buildings they have seen, whether or not these still stand,
  * and straight at the ones they have never seen.
  */
final class PathingSuite extends FunSuite:
  import PathingWorld.*

  private inline val CrossingTicks = 700
  private val Unit1: EntityId = FirstUnit
  private val Depot: EntityId = EntityId(FirstUnit.value + 1)

  /** One unit of player 1 at `West`, without any building in the gaps. */
  private def lone(kind: UnitKindId, map: StaticMap = wallMap): World = start(map).spawn(player1, kind, West)

  /** The same with a depot of player 2 that player 1 has never seen. */
  private def withUnseen(kind: UnitKindId, at: Vec2, map: StaticMap = wallMap): World =
    val world: World = lone(kind, map).spawn(player2, depotKind, at)
    assert(!world.remembers(Depot) && !world.sees(at), "The depot is known from the start")
    world
  end withUnseen

  /** The same with a depot of player 2 that player 1 has seen, but does not see any more. */
  private def withRemembered(kind: UnitKindId, at: Vec2): World =
    val scouted: World = lone(kind).spawn(player2, depotKind, at).spawn(player1, flyerKind, at)
    assert(scouted.remembers(Depot))
    val world: World = scouted.destroy(scouted.lastId)
    assert(world.remembers(Depot) && !world.sees(at))
    world
  end withRemembered

  private def knowsAsFree(world: World, anchor: TileCoord): Boolean =
    PlayerKnowledge.canPlace(world.state, world.rules.map, world.rules.specOf(depotKind).get, anchor, player1)
  end knowsAsFree

  private def crossing(world: World): Vector[World] =
    val history: Vector[World] = world.order(moveTo(East), Unit1).history(CrossingTicks)
    assert(history.last.isAt(Unit1, East) && history.last.isIdle(Unit1), s"Ended at ${history.last.pos(Unit1)}")
    assertNeverInside(history, Unit1)
    history
  end crossing

  private def assertNeverInside(history: Vector[World], ids: EntityId*)(using Location): Unit =
    history.foreach: world =>
      ids.foreach(id => assert(world.isClear(id), s"$id is inside an obstacle at ${world.pos(id)}"))
  end assertNeverInside

  /** Asserts that `ids` take exactly the same steps in both histories while `isSecret` holds in the first one. Returns
    * for how many ticks it did.
    */
  private def assertSameSteps(a: Vector[World], b: Vector[World], ids: EntityId*)(isSecret: World => Boolean)(using
    Location,
  ): Int =
    val ticks: Int = a.takeWhile(isSecret).size
    // The step into the tick of the discovery was still taken without knowing.
    a.zip(b).take(ticks + 1).foreach: (inA, inB) =>
      ids.foreach(id => assertEquals(inA.pos(id), inB.pos(id), s"$id gives the secret away"))
    ticks
  end assertSameSteps

  /** Asserts that the unit never turns back on its way, apart from small detours around corners. */
  private def assertNoDithering(history: Vector[World], id: EntityId, target: Vec2)(using Location): Unit =
    var best: Int = Int.MaxValue
    history.foreach: world =>
      val distance: Int = world.knownDistance(id, target)
      assert(distance <= best.toLong + 20L, s"Turned back at ${world.pos(id)}: $distance after $best")
      best = math.min(best, distance)
  end assertNoDithering

  test("without buildings every ground unit takes the shorter way through the north"):
    groundKinds.foreach: kind =>
      val history: Vector[World] = crossing(lone(kind))
      assert(passed(history, Unit1, NorthGap), nameOf(kind))
      assertNoDithering(history, Unit1, East)

  groundKinds.foreach: kind =>
    test(s"${nameOf(kind)}: walks at an unseen building like it was not there, and around it once discovered"):
      val history: Vector[World] = crossing(withUnseen(kind, NorthGap))
      val without: Vector[World] = lone(kind).order(moveTo(East), Unit1).history(CrossingTicks)
      val discovered: Int = assertSameSteps(history, without, Unit1)(!_.remembers(Depot))
      assert(discovered > 20, s"Discovered after $discovered ticks")
      assert(discovered < history.size, "Never discovered")
      assert(!passed(history, Unit1, NorthGap) && passed(history, Unit1, SouthGap))
      assertNoDithering(history.drop(discovered), Unit1, East)
      assert(history.drop(discovered).forall(_.remembers(Depot)), "Forgot the building on the way")

    test(s"${nameOf(kind)}: walks around a remembered building right away, whether or not it still stands"):
      val standing: World = withRemembered(kind, NorthGap)
      val gone: World = standing.destroy(Depot)
      assert(!gone.has(Depot) && gone.remembers(Depot))
      val around: Vector[World] = crossing(standing)
      val aroundNothing: Vector[World] = crossing(gone)
      Vector(around, aroundNothing).foreach: history =>
        assert(!passed(history, Unit1, NorthGap) && passed(history, Unit1, SouthGap))
        assertNoDithering(history, Unit1, East)
      assertSameSteps(aroundNothing, around, Unit1)(_.remembers(Depot))

    test(s"${nameOf(kind)}: goes back to the short way when somebody sees that the building is gone"):
      val gone: World = withRemembered(kind, NorthGap).destroy(Depot)
      val walking: World = gone.order(moveTo(East), Unit1).run(3)
      val seen: World = walking.spawn(player1, flyerKind, NorthGap)
      assert(!seen.remembers(Depot))
      val history: Vector[World] = seen.history(CrossingTicks)
      assert(passed(history, Unit1, NorthGap) && history.last.isAt(Unit1, East))
      assertNoDithering(history, Unit1, East)

    test(s"${nameOf(kind)}: turns around when somebody else discovers a building on its way"):
      val walking: World = withUnseen(kind, NorthGap).order(moveTo(East), Unit1).run(10)
      val seen: World = walking.spawn(player1, flyerKind, Vec2.fromInts(27, 2))
      assert(seen.remembers(Depot))
      val history: Vector[World] = seen.history(CrossingTicks)
      assert(!passed(history, Unit1, NorthGap) && history.last.isAt(Unit1, East))
      assertNoDithering(history, Unit1, East)

    test(s"${nameOf(kind)}: reacts at once to its own player's buildings, also far out of its sight"):
      val walking: World = lone(kind).order(moveTo(East), Unit1).run(10)
      val blocked: World = walking.spawn(player1, depotKind, NorthGap)
      val before: Int = walking.knownDistance(Unit1, East)
      assert(blocked.knownDistance(Unit1, East) > before)
      val around: Vector[World] = blocked.history(CrossingTicks)
      assert(passed(around, Unit1, SouthGap) && around.last.isAt(Unit1, East))
      assertNoDithering(around, Unit1, East)
      val reopened: Vector[World] = blocked.run(5).destroy(blocked.lastId).history(CrossingTicks)
      assert(passed(reopened, Unit1, NorthGap) && reopened.last.isAt(Unit1, East))

    test(s"${nameOf(kind)}: discovers a building at the top of a ramp by walking into it, and takes the other ramp"):
      val history: Vector[World] = crossing(withUnseen(kind, NorthRampTop, rampMap))
      val discovered: Int = history.indexWhere(_.remembers(Depot))
      assert(discovered > 0)
      assert(!history(discovered).sees(NorthRampTop), "Saw it from below")
      assert(passed(history, Unit1, SouthRampTop))
      assertNoDithering(history.drop(discovered), Unit1, East)

    test(s"${nameOf(kind)}: with both ways closed it stays on its side, and goes on when one opens in sight"):
      val closed: World = withUnseen(kind, NorthGap).spawn(player2, depotKind, SouthGap)
      val south: EntityId = closed.lastId
      val history: Vector[World] = closed.order(moveTo(East), Unit1).history(CrossingTicks)
      assertNeverInside(history, Unit1)
      assert(history.last.remembers(Depot) && history.last.remembers(south))
      assert(history.last.pos(Unit1).x < Fixed.fromInt(24))
      val opened: World = history.last.spawn(player1, flyerKind, SouthGap).destroy(south)
      assert(!opened.remembers(south))
      val onward: Vector[World] = opened.history(CrossingTicks)
      assert(passed(onward, Unit1, SouthGap) && onward.last.isAt(Unit1, East))

  test("a flying unit ignores buildings, known or not"):
    Vector(lone(flyerKind), withUnseen(flyerKind, NorthGap), withRemembered(flyerKind, NorthGap)).foreach: world =>
      val history: Vector[World] = world.order(moveTo(East), Unit1).history(200)
      assert(history.forall(_.pos(Unit1).y == West.y), "Left the straight line")
      assert(history.last.isAt(Unit1, East))

  test("a flying unit does not discover what it cannot see by touching it"):
    val world: World = start(rampMap).spawn(player2, depotKind, NorthRampTop)
    assert(!world.spawn(player1, blindFlyerKind, NorthRampTop).remembers(world.lastId))

  test("a blind unit only discovers a building that it touches, and only for its own player"):
    val depotAt: Vec2 = Vec2.fromInts(30, 16)
    val world: World = start(openMap).spawn(player2, depotKind, depotAt)
    val depot: EntityId = world.lastId
    // The walls are 1 tile from the center, the unit has a radius of 0.375 and steps 0.2 tiles per tick.
    def besideWall(gapEighths: Long): Vec2 = Vec2(depotAt.x - Fixed.fromRatio(11L + gapEighths, 8L), depotAt.y)
    assert(world.spawn(player1, blindKind, besideWall(1L)).remembers(depot))
    assert(!world.spawn(player1, blindKind, besideWall(2L)).remembers(depot))
    val touching: World = world.spawn(player1, blindKind, besideWall(1L))
    assert(!touching.sees(depotAt))
    val site: TileCoord = TileCoord(29, 15)
    assert(!knowsAsFree(touching, site))
    assert(knowsAsFree(world, site))

  test("a blind unit that touches the ground of a destroyed building learns that it is gone"):
    val depotAt: Vec2 = Vec2.fromInts(30, 16)
    val world: World = start(openMap).spawn(player2, depotKind, depotAt)
    val depot: EntityId = world.lastId
    val scouted: World = world.spawn(player1, flyerKind, depotAt)
    val ghost: World = scouted.destroy(scouted.lastId).destroy(depot)
    assert(ghost.remembers(depot))
    assert(ghost.spawn(player1, blindKind, Vec2.fromInts(27, 16)).remembers(depot))
    assert(!ghost.spawn(player1, blindKind, Vec2.fromInts(29, 16)).remembers(depot))
    assert(ghost.spawn(player1, blindFlyerKind, depotAt).remembers(depot), "A flyer touches nothing")

  test("a building that goes up out of sight while the unit is on its way is discovered on arrival"):
    Vector(1, 20, 40).foreach: delay =>
      val plain: World = lone(marineKind).order(moveTo(East), Unit1).run(delay)
      val history: Vector[World] = plain.spawn(player2, depotKind, NorthGap).history(CrossingTicks)
      val discovered: Int = assertSameSteps(history, plain.history(CrossingTicks), Unit1)(!_.remembers(Depot))
      assert(discovered > 0 && discovered < history.size)
      assert(passed(history, Unit1, SouthGap) && history.last.isAt(Unit1, East))
      assertNeverInside(history, Unit1)

  test("a building that a worker really puts up is avoided once in sight, and its ground is free again once cancelled"):
    val worker: EntityId = EntityId(Unit1.value + 1)
    val site: EntityId = EntityId(Unit1.value + 2)
    val place: CommandPayload = CommandPayload.PlaceBuilding(worker, depotKind, TileCoord(24, 6), queued = false)
    val ordered: World = lone(marineKind)
      .spawn(player2, workerKind, Vec2.fromInts(28, 7))
      .command(player2, place)
      .runUntil(100, "construction starts")(_.has(site))
    assert(ordered.state.underConstruction.contains(site.value) && !ordered.remembers(site))
    val walking: World = ordered.order(moveTo(East), Unit1)
    val met: World = walking.runUntil(200, "the site is discovered")(_.remembers(site))
    assert(met.knownDistance(Unit1, East) > walking.knownDistance(Unit1, East))
    assert(passed(met.history(CrossingTicks), Unit1, SouthGap))

    // Cancelled in sight, the way is free at once.
    val cancelled: World = met.command(player2, CommandPayload.CancelConstruction(site))
    assert(!cancelled.has(site) && !cancelled.remembers(site))
    val through: Vector[World] = cancelled.history(CrossingTicks)
    assert(passed(through, Unit1, NorthGap) && through.last.isAt(Unit1, East))

    // Cancelled after the unit has turned away, nobody knows.
    // The way south leads past the gap, so it takes a while until no part of the site is in sight.
    val tiles: Vector[Vec2] =
      for
        y <- Vector(6, 7)
        x <- Vector(24, 25)
      yield wallMap.tileCenter(TileCoord(x, y))
    val away: World = met.runUntil(200, "the site is out of sight")(world => !tiles.exists(world.sees(_)))
    val secret: World = away.command(player2, CommandPayload.CancelConstruction(site))
    assert(!secret.has(site) && secret.remembers(site))
    val history: Vector[World] = secret.history(CrossingTicks)
    assert(passed(history, Unit1, SouthGap) && !passed(history, Unit1, NorthGap))
    assertSameSteps(history, away.step.history(CrossingTicks), Unit1)(_.remembers(site))

  test("a building that goes up and is destroyed again unseen never makes a difference"):
    val walking: World = lone(marineKind).order(moveTo(East), Unit1).run(5)
    val rebuilt: World = walking.spawn(player2, depotKind, NorthGap).run(5).destroy(Depot)
    val history: Vector[World] = rebuilt.history(CrossingTicks)
    val plain: Vector[World] = walking.run(5).history(CrossingTicks)
    assertEquals(assertSameSteps(history, plain, Unit1)(!_.remembers(Depot)), CrossingTicks + 1)

  test("a remembered building replaced by another one out of sight stays as remembered until it is seen"):
    val gone: World = withRemembered(marineKind, NorthGap).destroy(Depot)
    val replaced: World = gone.spawn(player2, barracksKind, Vec2.fromInts(28, 8))
    val barracks: EntityId = replaced.lastId
    val aroundOld: Vector[World] = crossing(replaced)
    assertSameSteps(aroundOld, crossing(gone), Unit1)(world => world.remembers(Depot) && !world.remembers(barracks))
    val seen: World = replaced.spawn(player1, flyerKind, NorthGap)
    assert(!seen.remembers(Depot) && seen.remembers(barracks))
    assert(passed(crossing(seen), Unit1, NorthGap))

  test("every order that makes a unit walk avoids buildings by what is known"):
    val orders: Vector[(String, UnitOrder)] = Vector(
      "move" -> UnitOrder.MoveTo(East),
      "attack-move" -> UnitOrder.AttackMove(East),
      "patrol" -> UnitOrder.Patrol(East, None),
    )
    orders.foreach: (name, order) =>
      val history: Vector[World] = withUnseen(marineKind, NorthGap).order(order, Unit1).history(CrossingTicks)
      val plain: Vector[World] = lone(marineKind).order(order, Unit1).history(CrossingTicks)
      assert(assertSameSteps(history, plain, Unit1)(!_.remembers(Depot)) > 20, name)
      assert(history.exists(_.isAt(Unit1, East)), name)
      assert(passed(history, Unit1, SouthGap) && !passed(history, Unit1, NorthGap), name)
      assertNeverInside(history, Unit1)

  test("a patrol goes back and forth, and changes its way with what its player knows"):
    val patrol: UnitOrder = UnitOrder.Patrol(East, None)
    val around: World =
      withRemembered(marineKind, NorthGap).order(patrol, Unit1).runUntil(CrossingTicks, "east")(_.isAt(Unit1, East))
    val back: Vector[World] = around.history(CrossingTicks).takeWhile(!_.isAt(Unit1, West))
    assert(back.size <= CrossingTicks && passed(back, Unit1, SouthGap) && !passed(back, Unit1, NorthGap))
    val free: World = back.last.spawn(player1, flyerKind, NorthGap).destroy(Depot).run(20)
    val again: Vector[World] = free.history(CrossingTicks).takeWhile(!_.isAt(Unit1, East))
    assert(again.size <= CrossingTicks && passed(again, Unit1, NorthGap))

  test("queued waypoints are each reached by what is known at the time"):
    val between: Vec2 = Vec2.fromInts(36, 4)
    val history: Vector[World] = withUnseen(marineKind, NorthGap)
      .order(moveTo(East), Unit1)
      .queue(moveTo(between), Unit1)
      .queue(moveTo(West), Unit1)
      .history(2 * CrossingTicks)
    val visits: Vector[Int] =
      Vector(East, between).map(target => history.indexWhere(_.isAt(Unit1, target)))
    assert(visits.forall(_ > 0) && visits(0) < visits(1), s"$visits")
    assert(history.last.isAt(Unit1, West) && history.last.isIdle(Unit1))
    assert(!passed(history, Unit1, NorthGap))

  test("attack-moving soldiers destroy the building they discover in their way and go through"):
    val soldiers: Vector[EntityId] = Vector.tabulate(4)(i => EntityId(FirstUnit.value + i))
    val world: World = start(wallMap)
      .spawn(player1, soldierKind, Vector.tabulate(4)(i => Vec2.fromInts(7 + i, 14))*)
      .spawn(player2, depotKind, NorthGap)
    val depot: EntityId = world.lastId
    val history: Vector[World] = world.order(UnitOrder.AttackMove(East), soldiers*).history(CrossingTicks)
    assert(!history.last.has(depot) && !history.last.remembers(depot))
    soldiers.foreach: id =>
      assert(passed(history, id, NorthGap) && !passed(history, id, SouthGap))
      assert(history.last.pos(id).distanceTo(East) <= Fixed.fromInt(3), s"Ended at ${history.last.pos(id)}")
    assertNeverInside(history, soldiers*)

  test("a worker keeps mining through the other gap when a building closes the one it uses"):
    val patch: Vec2 = Vec2.fromInts(33, 14)
    val withPatch: World = start(wallMap)
      .spawn(player1, baseKind, Vec2.fromInts(16, 14))
      .spawn(player1, workerKind, Vec2.fromInts(19, 14))
      .reduce(WorldDelta.SpawnResource(ResourceKind.Minerals, patch, 1000))
    val worker: EntityId = EntityId(FirstUnit.value + 1)
    val mining: World = withPatch.order(UnitOrder.Gather(withPatch.lastId), worker)
    def deposits(world: World): Int = world.events.count(_.tag == GameEvent.ResourcesDepositedTag)
    val first: Vector[World] = mining.history(600)
    val delivered: World = first.find(deposits(_) == 1).get
    assert(passed(first, worker, NorthGap))
    val closed: World = delivered.spawn(player2, depotKind, NorthGap)
    val later: Vector[World] = closed.history(1500)
    val discovered: Int = later.indexWhere(_.remembers(closed.lastId))
    assert(discovered >= 0 && deposits(later.last) >= 3, s"${deposits(later.last)} deposits")
    assert(passed(later, worker, SouthGap) && !passed(later, worker, NorthGap))
    assertNeverInside(later, worker)

  test("each player's units go by what their own player knows"):
    val mine: EntityId = FirstUnit
    val theirs: EntityId = EntityId(FirstUnit.value + 1)
    // The depot belongs to player 2, whose unit therefore knows about it from the start.
    val world: World = start(wallMap)
      .spawn(player1, marineKind, Vec2.fromInts(8, 12))
      .spawn(player2, marineKind, Vec2.fromInts(8, 16))
      .spawn(player2, depotKind, NorthGap)
    val depot: EntityId = world.lastId
    val moving: World = world
      .command(player1, CommandPayload.IssueOrder(Vector(mine), moveTo(East), queued = false))
      .command(player2, CommandPayload.IssueOrder(Vector(theirs), moveTo(East), queued = false))
    val history: Vector[World] = moving.history(CrossingTicks)
    val early: World = history(20)
    assert(!early.remembers(depot))
    assert(early.pos(mine).y < world.pos(mine).y, "Player 1 should head north")
    assert(early.pos(theirs).y > world.pos(theirs).y, "Player 2 should head south")
    assert(passed(history, mine, SouthGap) && passed(history, theirs, SouthGap))

  test("a mixed army arrives together after discovering that its way is closed"):
    val kinds: Vector[UnitKindId] = Vector.tabulate(24)(i => groundKinds(i % groundKinds.size))
    val army: World = kinds.zipWithIndex.foldLeft(start(wallMap)):
      case (world, (kind, i)) => world.spawn(player1, kind, Vec2.fromInts(4 + 2 * (i % 6), 10 + 2 * (i / 6)))
    val ids: Vector[EntityId] = Vector.tabulate(kinds.size)(i => EntityId(FirstUnit.value + i))
    val closed: World = army.spawn(player2, depotKind, NorthGap)
    val history: Vector[World] = closed.order(moveTo(East), ids*).history(1200)
    assert(history.last.remembers(closed.lastId))
    assertNeverInside(history, ids*)
    ids.foreach: id =>
      assert(!passed(history, id, NorthGap), s"$id walked through the building")
      assert(history.last.pos(id).distanceTo(East) <= Fixed.fromInt(6), s"$id ended at ${history.last.pos(id)}")

  test("a goal inside a building: unseen it is approached like free ground, known it is approached to the walls"):
    val target: Vec2 = Vec2.fromInts(30, 16)
    val plain: World = lone(marineKind, openMap)
    val occupied: World = plain.spawn(player2, baseKind, target)
    val history: Vector[World] = occupied.order(moveTo(target), Unit1).history(300)
    val discovered: Int = assertSameSteps(
      history,
      plain.order(moveTo(target), Unit1).history(300),
      Unit1,
    )(!_.remembers(occupied.lastId))
    assert(discovered > 20 && discovered < 300)
    assertNeverInside(history, Unit1)
    assert(history.last.pos(Unit1).distanceTo(target) <= Fixed.fromInt(4), s"Ended at ${history.last.pos(Unit1)}")

  test("units sent into a building each go to the side they come from, for even and odd sizes"):
    Vector((depotKind, 2), (barracksKind, 3), (baseKind, 4)).foreach: (kind, footprint) =>
      val center: Vec2 = Reducer.footprintCenter(TileCoord(20, 14), footprint)
      val half: Fixed = Fixed.fromRatio(footprint.toLong, 2L)
      val directions: Vector[Vec2] = Vector(-Vec2.UnitX, Vec2.UnitX, -Vec2.UnitY, Vec2.UnitY)
      val units: Vector[EntityId] = Vector.tabulate(directions.size)(i => EntityId(FirstUnit.value + i))
      val world: World = start(openMap)
        .spawn(player1, workerKind, directions.map(direction => center + direction * Fixed.fromInt(7))*)
        .spawn(player1, kind, center)
      val history: Vector[World] = world.order(moveTo(center), units*).history(60)
      assertNeverInside(history, units*)
      units.zip(directions).foreach: (id, direction) =>
        val offset: Vec2 = history.last.pos(id) - center
        val outward: Fixed = offset.dot(direction)
        val sideways: Fixed = (offset - direction * outward).length
        assert(outward > half && outward < half + Fixed.One && sideways <= half, s"$footprint: $id ended at $offset")

  test("a building replaced by others on exactly the same ground gets a new flow field"):
    val center: Vec2 = Vec2.fromInts(30, 16)
    val world: World = lone(marineKind, openMap).spawn(player1, baseKind, center)
    val walking: World = world.order(moveTo(center), Unit1)
    val depots: Vector[Vec2] =
      for
        y <- Vector(15, 17)
        x <- Vector(29, 31)
      yield Vec2.fromInts(x, y)
    val replaced: World = walking.destroy(world.lastId).spawn(player1, depotKind, depots*)
    assertEquals(replaced.state.dynamicBlocked, walking.state.dynamicBlocked)
    def approached(world: World): Option[Footprint] =
      world.step.state.flowFieldCaches(player1.value).get(openMap.indexOf(30, 16)).flatMap(_.building)
    end approached
    assertEquals(approached(walking), Some(Footprint(TileCoord(28, 14), 4)))
    assertEquals(approached(replaced), Some(Footprint(TileCoord(30, 16), 2)))

  test("a row of unseen buildings across the way is discovered piece by piece and walked around"):
    val rows: Vector[Vec2] = Vector.tabulate(6)(i => Vec2.fromInts(26, 9 + 2 * i))
    val world: World = lone(marineKind, openMap).spawn(player2, depotKind, rows*)
    val ids: Range = Unit1.value + 1 to Unit1.value + rows.size
    val history: Vector[World] = crossing(world)
    val known: Vector[Int] = history.map(state => ids.count(id => state.remembers(EntityId(id))))
    assertEquals(known, known.sorted, "Forgot a standing building")
    assert(known.head == 0 && known.last > 0)

  test("changes that a player cannot see leave their flow fields untouched"):
    val walking: World = lone(marineKind).order(moveTo(East), Unit1).run(3)
    def fields(world: World): Any = world.state.flowFieldCaches(player1.value)
    val before: World = walking.step
    val hiddenChange: World = walking.spawn(player2, depotKind, NorthGap).step
    assert(!hiddenChange.remembers(Depot))
    assertEquals(fields(hiddenChange), fields(before))
    val ownChange: World = walking.spawn(player1, depotKind, NorthGap).step
    assertNotEquals(fields(ownChange), fields(before))

  test("a building destroyed in sight frees the way at once"):
    val met: World =
      withUnseen(marineKind, NorthGap).order(moveTo(East), Unit1).runUntil(300, "discovery")(_.remembers(Depot))
    val freed: World = met.command(player1, CommandPayload.DebugDealDamage(Depot, Fixed.fromInt(100)))
    assert(!freed.has(Depot) && !freed.remembers(Depot))
    val history: Vector[World] = freed.history(CrossingTicks)
    assert(passed(history, Unit1, NorthGap) && history.last.isAt(Unit1, East))

  test("the way is found again each time a gap is closed and opened"):
    // The flyer watches the north gap, so every change there is known at once.
    val watched: World = lone(marineKind).spawn(player1, flyerKind, NorthGap)
    val end: World = (0 until 4).foldLeft(watched.order(moveTo(East), Unit1)): (world, _) =>
      val open: Int = world.knownDistance(Unit1, East)
      val closed: World = world.spawn(player2, depotKind, NorthGap)
      assert(closed.knownDistance(Unit1, East) > open)
      val reopened: World = closed.run(6).destroy(closed.lastId)
      assert(reopened.knownDistance(Unit1, East) < closed.run(6).knownDistance(Unit1, East))
      reopened.run(6)
    val history: Vector[World] = end.history(CrossingTicks)
    assert(passed(history, Unit1, NorthGap) && history.last.isAt(Unit1, East))

  test("workers sent to build beyond a wall also go by what is known"):
    val site: TileCoord = TileCoord(38, 14)
    val place: CommandPayload = CommandPayload.PlaceBuilding(Unit1, depotKind, site, queued = false)
    val history: Vector[World] = withUnseen(workerKind, NorthGap).command(player1, place).history(2 * CrossingTicks)
    val plain: Vector[World] = lone(workerKind).command(player1, place).history(2 * CrossingTicks)
    assert(assertSameSteps(history, plain, Unit1)(!_.remembers(Depot)) > 20)
    assert(passed(history, Unit1, SouthGap))
    assert(history.last.state.hasCompletedBuilding(player1, depotKind))

  test("a unit beside a ghost building walks over its ground once it has seen that it is gone"):
    val corridor: StaticMap = StaticMap.fromBuilder(Width, Height): (_, y) =>
      if y < 14 || y > 15 then Tile.Wall else Tile.Open
    val inWay: Vec2 = Vec2.fromInts(25, 15)
    val world: World = start(corridor)
      .spawn(player1, marineKind, Vec2.fromInts(8, 15))
      .spawn(player2, depotKind, inWay)
      .spawn(player1, flyerKind, inWay)
    val ghost: World = world.destroy(world.lastId).destroy(Depot)
    assert(ghost.remembers(Depot))
    // No known way leads past the ghost, so the unit heads straight for its goal and sees the truth.
    val history: Vector[World] = ghost.order(moveTo(Vec2.fromInts(40, 15)), Unit1).history(400)
    assert(!history.last.remembers(Depot) && history.last.isAt(Unit1, Vec2.fromInts(40, 15)))

end PathingSuite
