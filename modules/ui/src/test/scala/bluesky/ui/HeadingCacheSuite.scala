package bluesky.ui

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.*
import munit.FunSuite
import scala.collection.immutable.IntMap

final class HeadingCacheSuite extends FunSuite:
  private inline val Tol = 1e-6
  private val p1: PlayerId = PlayerId(1)
  private val p2: PlayerId = PlayerId(2)
  private val marineSpec: UnitSpec =
    UnitSpec(UnitKinds.Marine, "Marine", Fixed.fromInt(45), Fixed.fromInt(4), Fixed.Half, 1, MovementLayer.Ground)

  test("resolve prioritizes combat target, then velocity, then cached heading, then player default"):
    val cache: HeadingCache = new HeadingCache()
    val u1: EntityBase = EntityBase(marineSpec, p1, Transform(Vec2.fromInts(4, 4), Fixed.Zero, Fixed.Half))
    val u2: EntityBase = EntityBase(marineSpec, p2, Transform(Vec2.fromInts(4, 10), Fixed.Zero, Fixed.Half))
    val baseState: GameState = GameState.initial(1L, Vector.empty).copy(entities = IntMap(1 -> u1, 2 -> u2))

    // Initial spawn defaults: P1 faces east (0), P2 faces west (Pi)
    assertEqualsDouble(cache.resolve(1, u1, baseState), 0.0, Tol)
    assertEqualsDouble(cache.resolve(2, u2, baseState), math.Pi, Tol)

    // Velocity heading when moving north (dy = -2 -> -Pi/2)
    val movingState: GameState = baseState.copy(velocities = IntMap(1 -> Vec2.fromInts(0, -2)))
    assertEqualsDouble(cache.resolve(1, u1, movingState), -math.Pi / 2.0, Tol)

    // Stopping preserves last heading instead of snapping back to 0
    assertEqualsDouble(cache.resolve(1, u1, baseState), -math.Pi / 2.0, Tol)

    // Combat target overrides velocity (target u2 is directly south -> +Pi/2)
    val fightingState: GameState =
      movingState.copy(combat = IntMap(1 -> CombatState(cooldownTicks = 0, targetId = Some(EntityId(2)))))
    assertEqualsDouble(cache.resolve(1, u1, fightingState), math.Pi / 2.0, Tol)

    // Pruning removes destroyed entities
    cache.prune(baseState.copy(entities = IntMap(1 -> u1)))
    assertEquals(cache.size, 1)

end HeadingCacheSuite
