package bluesky.ui

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.*
import bluesky.core.world.{ StaticMap, VisionGrid }
import bluesky.engine.NetworkStatus
import munit.FunSuite
import scala.collection.immutable.IntMap

final class WorldPickingSuite extends FunSuite:
  private val player1: PlayerId = PlayerId(1)
  private val player2: PlayerId = PlayerId(2)
  private val marineSpec: UnitSpec =
    UnitSpec(UnitKinds.Marine, "Marine", Fixed.fromInt(45), Fixed.fromInt(4), Fixed.Half, 1, MovementLayer.Ground)
  private val barracksSpec: UnitSpec = UnitSpec(
    UnitKinds.Barracks,
    "Barracks",
    Fixed.fromInt(350),
    Fixed.Zero,
    Fixed.fromInt(2),
    0,
    MovementLayer.Ground,
    footprintTiles = 3,
  )
  private val cam: Camera = Camera(originX = 0.0, originY = 0.0, pixelsPerTile = 20.0)

  private def stateWithEntities(): GameState =
    val entities: IntMap[EntityBase] = IntMap(
      1 -> EntityBase(marineSpec, player1, Transform(Vec2.fromInts(4, 4), Fixed.Zero, Fixed.Half)),
      2 -> EntityBase(marineSpec, player1, Transform(Vec2.fromInts(6, 4), Fixed.Zero, Fixed.Half)),
      3 -> EntityBase(marineSpec, player2, Transform(Vec2.fromInts(10, 4), Fixed.Zero, Fixed.Half)),
      4 -> EntityBase(UnitSpec.Resource, PlayerId.Neutral, Transform(Vec2.fromInts(14, 4), Fixed.Zero, Fixed.Half)),
      5 -> EntityBase(barracksSpec, player1, Transform(Vec2.fromInts(5, 5), Fixed.Zero, Fixed.fromInt(2))),
    )
    val resources: IntMap[ResourceNode] = IntMap(4 -> ResourceNode(ResourceKind.Minerals, 1500))
    GameState.initial(1L, Vector.empty).copy(entities = entities, resources = resources)
  end stateWithEntities

  test("selectSingleAt picks only friendly entities within padded click radius"):
    val state: GameState = stateWithEntities()
    val (sx1, sy1) = cam.worldToScreen(4.1, 4.1)
    assertEquals(WorldPicking.selectSingleAt(sx1, sy1, cam, state, player1), Set(EntityId(1)))

    val (sxEnemy, syEnemy) = cam.worldToScreen(10.0, 4.0)
    assertEquals(WorldPicking.selectSingleAt(sxEnemy, syEnemy, cam, state, player1), Set.empty)

  test("selectInBox prioritizes mobile units over buildings and falls back to buildings when no units match"):
    val state: GameState = stateWithEntities()
    // Box encloses Marines (1, 2) AND Barracks (5) -> selects only the mobile units (1, 2)
    val (x0, y0) = cam.worldToScreen(7.0, 6.0)
    val (x1, y1) = cam.worldToScreen(3.0, 2.0)
    assertEquals(WorldPicking.selectInBox(x0, y0, x1, y1, cam, state, player1), Set(EntityId(1), EntityId(2)))

    // Box encloses ONLY Barracks (5) -> selects Barracks (5)
    val (bx0, by0) = cam.worldToScreen(4.5, 4.5)
    val (bx1, by1) = cam.worldToScreen(5.5, 5.5)
    assertEquals(WorldPicking.selectInBox(bx0, by0, bx1, by1, cam, state, player1), Set(EntityId(5)))

  test("findEnemyAt respects Fog of War visibility and findResourceAt locates neutral resource patches"):
    val state: GameState = stateWithEntities()
    assertEquals(WorldPicking.findEnemyAt(10.0, 4.0, state, player1, None), Some(EntityId(3)))
    assertEquals(WorldPicking.findEnemyAt(4.0, 4.0, state, player1, None), None)
    assertEquals(WorldPicking.findEnemyAt(14.0, 4.0, state, player1, None), None)

    // With Fog of War active and P1 sight=8 from (4,4), enemy at (10,4) is visible (dist=6),
    // but an unexplored grid hides it cleanly
    val darkFog: VisionGrid = VisionGrid.update(None, StaticMap.open(20, 20), player1, IntMap.empty)
    assertEquals(WorldPicking.findEnemyAt(10.0, 4.0, state, player1, Some(darkFog)), None)

    assertEquals(WorldPicking.findResourceAt(14.0, 4.0, state), Some(EntityId(4)))
    assertEquals(WorldPicking.findResourceAt(4.0, 4.0, state), None)

  test("doubleToFixed and formatNetBadge produce deterministic conversions and labels"):
    assertEquals(WorldPicking.doubleToFixed(2.5), Fixed.fromInt(2) + Fixed.Half)
    assertEquals(WorldPicking.formatNetBadge(NetworkStatus.Running), "[NET: SYNC]")
    assertEquals(WorldPicking.formatNetBadge(NetworkStatus.WaitingForTurn(Tick(42L))), "[NET: WAIT T42]")
    assertEquals(WorldPicking.formatNetBadge(NetworkStatus.Desynced(Tick(10L), Vector.empty)), "[NET: DESYNC!]")

end WorldPickingSuite
