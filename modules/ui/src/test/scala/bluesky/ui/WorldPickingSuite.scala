package bluesky.ui

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.*
import bluesky.core.world.{ StaticMap, VisionGrid }
import bluesky.engine.{ NetworkStatus, RenderFrame }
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
  private val cam: Camera =
    Camera(focusX = 9.0, focusY = 5.0, distance = Camera.DefaultDistance, Viewport(1280.0, 820.0, 40.0))

  private def stateWithEntities(): GameState =
    val entities: IntMap[EntityBase] = IntMap(
      1 -> EntityBase(marineSpec, player1, Transform(Vec2.fromInts(4, 4), Fixed.Zero, Fixed.Half)),
      2 -> EntityBase(marineSpec, player1, Transform(Vec2.fromInts(6, 4), Fixed.Zero, Fixed.Half)),
      3 -> EntityBase(marineSpec, player2, Transform(Vec2.fromInts(10, 4), Fixed.Zero, Fixed.Half)),
      4 -> EntityBase(UnitSpec.Resource, PlayerId.Neutral, Transform(Vec2.fromInts(14, 4), Fixed.Zero, Fixed.Half)),
      5 -> EntityBase(barracksSpec, player1, Transform(Vec2.fromInts(5, 5), Fixed.Zero, Fixed.fromInt(2))),
    )
    val resources: IntMap[ResourceNode] = IntMap(4 -> ResourceNode(ResourceKind.Minerals, 1500, refineryId = None))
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

  test("selectInBox uses the screen rectangle, not the ground trapezoid under it"):
    val state: GameState = stateWithEntities()
    val p: ScreenPoint = cam.project(4.0, 4.0, BodyHeight.center(state.entities(1)))
    val hit: Set[EntityId] =
      WorldPicking.selectInBox(p.x - 3.0, p.y - 3.0, p.x + 3.0, p.y + 3.0, cam, state, player1)
    assertEquals(hit, Set(EntityId(1)))
    val justBeside: Set[EntityId] =
      WorldPicking.selectInBox(p.x + 1.0, p.y - 3.0, p.x + 7.0, p.y + 3.0, cam, state, player1)
    assertEquals(justBeside, Set.empty)

  test("enemy picking respects Fog of War visibility, and resource picking finds neutral patches"):
    val state: GameState = stateWithEntities()
    assertEquals(WorldPicking.findEnemyAt(10.0, 4.0, state, player1, None), Some(EntityId(3)))
    assertEquals(WorldPicking.findEnemyAt(4.0, 4.0, state, player1, None), None)
    assertEquals(WorldPicking.findEnemyAt(14.0, 4.0, state, player1, None), None)

    // With Fog of War active and P1 sight=8 from (4,4), enemy at (10,4) is visible (dist=6),
    // but an unexplored grid hides it cleanly
    val darkFog: VisionGrid = VisionGrid.update(None, StaticMap.open(20, 20), player1, IntMap.empty)
    assertEquals(WorldPicking.findEnemyAt(10.0, 4.0, state, player1, Some(darkFog)), None)

    val (ex, ey) = cam.worldToScreen(10.0, 4.0)
    assertEquals(WorldPicking.findEnemyAtScreen(ex, ey, cam, state, player1, None), Some(EntityId(3)))
    assertEquals(WorldPicking.findEnemyAtScreen(ex, ey, cam, state, player1, Some(darkFog)), None)

    val (rx, ry) = cam.worldToScreen(14.0, 4.0)
    assertEquals(WorldPicking.findResourceAtScreen(rx, ry, cam, state), Some(EntityId(4)))
    assertEquals(WorldPicking.findResourceAtScreen(ex, ey, cam, state), None)

  test("gather targets are minerals, and gas only by clicking the player's own finished refinery"):
    val refinerySpec: UnitSpec = UnitSpec(
      UnitKinds.Refinery,
      "Refinery",
      Fixed.fromInt(300),
      Fixed.Zero,
      Fixed.fromRatio(3L, 2L),
      0,
      MovementLayer.Ground,
      footprintTiles = 3,
      isRefinery = true,
    )
    val geyserAt: Transform = Transform(Vec2.fromInts(10, 8), Fixed.Zero, Fixed.Half)
    val refinery: EntityBase = EntityBase(refinerySpec, player1, geyserAt.copy(radius = refinerySpec.radius))
    val base: GameState = stateWithEntities()
    val bare: GameState = base.copy(
      entities = base.entities.updated(6, EntityBase(UnitSpec.Resource, PlayerId.Neutral, geyserAt)),
      resources = base.resources.updated(6, ResourceNode(ResourceKind.Gas, 2000, refineryId = None)),
    )
    def withRefinery(owner: PlayerId): GameState = bare.copy(
      entities = bare.entities.updated(7, refinery.copy(owner = owner)),
      resources = bare.resources.updated(6, ResourceNode(ResourceKind.Gas, 2000, refineryId = Some(EntityId(7)))),
    )
    end withRefinery
    val built: GameState = withRefinery(player1)
    val unfinished: GameState =
      built.copy(underConstruction = IntMap(7 -> ConstructionState(5, 10, TileCoord(9, 7), None)))

    val center: ScreenPoint = cam.project(10.0, 8.0, BodyHeight.center(refinery))
    // Near the edge of the refinery, well outside the geyser itself
    val edgeX: Double = center.x + 1.4 * center.pixelsPerTile
    def gasAt(sx: Double, state: GameState): Option[EntityId] =
      WorldPicking.findGatherTargetAtScreen(sx, center.y, cam, state, player1)
    end gasAt
    assertEquals(gasAt(center.x, built), Some(EntityId(6)))
    assertEquals(gasAt(edgeX, built), Some(EntityId(6)))
    Vector(bare, unfinished, withRefinery(player2)).foreach(state => assertEquals(gasAt(center.x, state), None))

    val (mx, my) = cam.worldToScreen(14.0, 4.0)
    assertEquals(WorldPicking.findGatherTargetAtScreen(mx, my, cam, bare, player1), Some(EntityId(4)))

  test("doubleToFixed and formatNetBadge produce deterministic conversions and labels"):
    assertEquals(WorldPicking.doubleToFixed(2.5), Fixed.fromInt(2) + Fixed.Half)
    assertEquals(WorldPicking.formatNetBadge(NetworkStatus.Running), "[NET: SYNC]")
    assertEquals(WorldPicking.formatNetBadge(NetworkStatus.WaitingForTurn(Tick(42L))), "[NET: WAIT T42]")
    assertEquals(WorldPicking.formatNetBadge(NetworkStatus.Desynced(Tick(10L), Vector.empty)), "[NET: DESYNC!]")

  test("right-clicking finds paused buildings of the player, but not ones with a builder"):
    val depot: UnitSpec = UnitSpec(
      kind = UnitKindId(30),
      name = "Depot",
      maxHp = Fixed.fromInt(100),
      moveSpeed = Fixed.Zero,
      radius = Fixed.One,
      supplyCost = 0,
      layer = MovementLayer.Ground,
      footprintTiles = 2,
    )
    val owner: PlayerId = PlayerId(1)
    val base: EntityBase = EntityBase(depot, owner, Transform(Vec2.fromInts(9, 5), Fixed.Zero, depot.radius))
    def withBuilder(builderId: Option[EntityId]): GameState =
      GameState
        .initial(1L, Vector.empty)
        .copy(
          entities = IntMap(3 -> base),
          underConstruction = IntMap(3 -> ConstructionState(5, 10, TileCoord(8, 4), builderId)),
        )
    end withBuilder
    def find(state: GameState, player: PlayerId): Option[EntityId] =
      val (sx, sy) = cam.worldToScreen(9.0, 5.0)
      WorldPicking.findPausedBuildingAtScreen(sx, sy, cam, state, player)
    end find
    assertEquals(find(withBuilder(None), owner), Some(EntityId(3)))
    assertEquals(find(withBuilder(Some(EntityId(8))), owner), None)
    assertEquals(find(withBuilder(None), PlayerId(2)), None)

  test("interpolated picking matches the drawn position between previous and current ticks"):
    val marinePrev: EntityBase = EntityBase(marineSpec, player1, Transform(Vec2.fromInts(4, 4), Fixed.Zero, Fixed.Half))
    val marineCurr: EntityBase = EntityBase(marineSpec, player1, Transform(Vec2.fromInts(8, 4), Fixed.Zero, Fixed.Half))
    val enemyPrev: EntityBase = EntityBase(marineSpec, player2, Transform(Vec2.fromInts(10, 4), Fixed.Zero, Fixed.Half))
    val enemyCurr: EntityBase = EntityBase(marineSpec, player2, Transform(Vec2.fromInts(14, 4), Fixed.Zero, Fixed.Half))
    val prev: GameState =
      GameState.initial(1L, Vector.empty).copy(entities = IntMap(1 -> marinePrev, 3 -> enemyPrev))
    val curr: GameState =
      GameState.initial(1L, Vector.empty).copy(entities = IntMap(1 -> marineCurr, 3 -> enemyCurr))
    val frame: RenderFrame = RenderFrame(prev, curr, 0L)
    val alpha: Double = 0.25 // drawn at x = 5.0 for Marine 1 and x = 11.0 for Enemy 3

    val drawnMarine: ScreenPoint = cam.project(5.0, 4.0, BodyHeight.center(marineCurr))
    val currMarine: ScreenPoint = cam.project(8.0, 4.0, BodyHeight.center(marineCurr))
    assertEquals(
      WorldPicking.selectSingleAt(drawnMarine.x, drawnMarine.y, cam, frame, alpha, player1),
      Set(EntityId(1)),
    )
    assertEquals(WorldPicking.selectSingleAt(currMarine.x, currMarine.y, cam, frame, alpha, player1), Set.empty)

    assertEquals(
      WorldPicking.selectInBox(
        drawnMarine.x - 4.0,
        drawnMarine.y - 4.0,
        drawnMarine.x + 4.0,
        drawnMarine.y + 4.0,
        cam,
        frame,
        alpha,
        player1,
      ),
      Set(EntityId(1)),
    )
    assertEquals(
      WorldPicking.selectInBox(
        currMarine.x - 4.0,
        currMarine.y - 4.0,
        currMarine.x + 4.0,
        currMarine.y + 4.0,
        cam,
        frame,
        alpha,
        player1,
      ),
      Set.empty,
    )

    val drawnEnemy: ScreenPoint = cam.project(11.0, 4.0, BodyHeight.center(enemyCurr))
    val currEnemy: ScreenPoint = cam.project(14.0, 4.0, BodyHeight.center(enemyCurr))
    assertEquals(
      WorldPicking.findEnemyAtScreen(drawnEnemy.x, drawnEnemy.y, cam, frame, alpha, player1, None),
      Some(EntityId(3)),
    )
    assertEquals(WorldPicking.findEnemyAtScreen(currEnemy.x, currEnemy.y, cam, frame, alpha, player1, None), None)

  test("small units use MinUnitPickRadiusTiles so workers are easier to click"):
    val workerSpec: UnitSpec = UnitSpec(
      UnitKinds.Worker,
      "Worker",
      Fixed.fromInt(45),
      Fixed.fromInt(3),
      Fixed.fromRatio(1L, 3L),
      1,
      MovementLayer.Ground,
      isWorker = true,
    )
    val worker: EntityBase =
      EntityBase(workerSpec, player1, Transform(Vec2.fromInts(9, 5), Fixed.Zero, workerSpec.radius))
    val state: GameState = GameState.initial(1L, Vector.empty).copy(entities = IntMap(1 -> worker))
    val center: ScreenPoint = cam.project(9.0, 5.0, BodyHeight.center(worker))

    // 0.65 tiles is outside old radius + padding (0.583) but inside MinUnitPickRadiusTiles (0.75)
    val withinMin: Double = center.x + 0.65 * center.pixelsPerTile
    val outsideMin: Double = center.x + 0.85 * center.pixelsPerTile
    assertEquals(WorldPicking.selectSingleAt(withinMin, center.y, cam, state, player1), Set(EntityId(1)))
    assertEquals(WorldPicking.selectSingleAt(outsideMin, center.y, cam, state, player1), Set.empty)

end WorldPickingSuite
