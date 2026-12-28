package bluesky.ui

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.*
import munit.FunSuite
import scala.collection.immutable.IntMap

final class HeadingCacheSuite extends FunSuite:
  private inline val Tol = 1e-6f
  private val p1: PlayerId = PlayerId(1)
  private val p2: PlayerId = PlayerId(2)
  private val marineSpec: UnitSpec =
    UnitSpec(UnitKinds.Marine, "Marine", Fixed.fromInt(45), Fixed.fromInt(4), Fixed.Half, 1, MovementLayer.Ground)

  private def assertFacing(heading: Rotation, x: Float, y: Float): Unit =
    assertEqualsFloat(heading.cos, x, Tol)
    assertEqualsFloat(heading.sin, y, Tol)
  end assertFacing

  test("resolve prioritizes combat target, then velocity, then cached heading, then player default"):
    val cache: HeadingCache = new HeadingCache()
    val u1: EntityBase = EntityBase(marineSpec, p1, Transform(Vec2.fromInts(4, 4), Fixed.Zero, Fixed.Half))
    val u2: EntityBase = EntityBase(marineSpec, p2, Transform(Vec2.fromInts(4, 10), Fixed.Zero, Fixed.Half))
    val baseState: GameState = GameState.initial(1L, Vector.empty).copy(entities = IntMap(1 -> u1, 2 -> u2))

    // Initial spawn defaults: P1 faces east, P2 faces west
    assertFacing(cache.resolve(1, u1, baseState), 1.0f, 0.0f)
    assertFacing(cache.resolve(2, u2, baseState), -1.0f, 0.0f)

    // Velocity heading when moving north (dy = -2)
    val movingState: GameState = baseState.copy(
      velocities = IntMap(1 -> Vec2.fromInts(0, -2)),
      orders = IntMap(1 -> OrderQueue(Vector(UnitOrder.MoveTo(Vec2.fromInts(4, 0))))),
    )
    assertFacing(cache.resolve(1, u1, movingState), 0.0f, -1.0f)

    // Stopping preserves last heading instead of snapping back to east
    assertFacing(cache.resolve(1, u1, baseState), 0.0f, -1.0f)

    // Combat target overrides velocity (target u2 is directly south)
    val fightingState: GameState =
      movingState.copy(combat = IntMap(1 -> CombatState(cooldownTicks = 0, targetId = Some(EntityId(2)))))
    assertFacing(cache.resolve(1, u1, fightingState), 0.0f, 1.0f)

    // A target on the same spot gives no direction, so the unit keeps facing south
    val overlapping: GameState = fightingState.copy(entities = IntMap(1 -> u1, 2 -> u2.copy(transform = u1.transform)))
    assertFacing(cache.resolve(1, u1, overlapping), 0.0f, 1.0f)

    // Pruning removes destroyed entities
    cache.prune(baseState.copy(entities = IntMap(1 -> u1)))
    assertEquals(cache.size, 1)

  test("a parked unit that is pushed aside keeps facing the same way, a harvesting worker without an order turns"):
    val cache: HeadingCache = new HeadingCache()
    val u1: EntityBase = EntityBase(marineSpec, p1, Transform(Vec2.fromInts(4, 4), Fixed.Zero, Fixed.Half))
    val pushed: GameState = GameState
      .initial(1L, Vector.empty)
      .copy(entities = IntMap(1 -> u1), velocities = IntMap(1 -> Vec2.fromInts(0, -2)))
    assertFacing(cache.resolve(1, u1, pushed), 1.0f, 0.0f)
    assertFacing(cache.resolve(1, u1, pushed.copy(orders = IntMap(1 -> OrderQueue.Empty))), 1.0f, 0.0f)

    val harvester: HarvesterState = HarvesterState(EntityId(9), None, HarvestStage.MovingToResource, 0)
    assertFacing(cache.resolve(1, u1, pushed.copy(harvesters = IntMap(1 -> harvester))), 0.0f, -1.0f)

  test("Rotation.along matches the angle of the direction"):
    val expected: Rotation = Rotation.ofAngle(math.atan2(-3.0, 4.0))
    assertFacing(Rotation.along(4.0, -3.0), expected.cos, expected.sin)

end HeadingCacheSuite
