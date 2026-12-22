package bluesky.ui

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.*
import bluesky.engine.RenderFrame
import munit.FunSuite
import scala.collection.immutable.IntMap

final class InterpolationSuite extends FunSuite:

  private inline val Tolerance = 1e-6
  private inline val TickDurationNanos = 50_000_000L
  private inline val TickStartNanos = 1_000_000_000L
  private inline val HalfTickNanos = 25_000_000L
  private inline val EntityRawId = 1

  private val kind: UnitKindId = UnitKindId(1)
  private val owner: PlayerId = PlayerId(1)
  private val radius: Fixed = Fixed.Half
  private val testSpec: UnitSpec = UnitSpec(
    kind = kind,
    name = "TestUnit",
    maxHp = Fixed.fromInt(50),
    moveSpeed = Fixed.fromInt(4),
    radius = radius,
    supplyCost = 1,
    layer = MovementLayer.Ground,
  )

  test("computeAlpha clamps cleanly to [0.0, 1.0]"):
    assertEqualsDouble(
      Interpolation.computeAlpha(TickStartNanos - 10L, TickStartNanos, TickDurationNanos),
      0.0,
      Tolerance,
    )
    assertEqualsDouble(
      Interpolation.computeAlpha(TickStartNanos + HalfTickNanos, TickStartNanos, TickDurationNanos),
      0.5,
      Tolerance,
    )
    assertEqualsDouble(
      Interpolation.computeAlpha(TickStartNanos + TickDurationNanos * 3L, TickStartNanos, TickDurationNanos),
      1.0,
      Tolerance,
    )

  test("interpolatedPosition linearly blends between previous and current state"):
    val prevBase: EntityBase = EntityBase(testSpec, owner, Transform(Vec2.fromInts(2, 4), Fixed.Zero, radius))
    val currBase: EntityBase = EntityBase(testSpec, owner, Transform(Vec2.fromInts(6, 8), Fixed.Zero, radius))
    val baseState: GameState = GameState.initial(1L, Vector.empty)
    val prevState: GameState = baseState.copy(entities = IntMap(EntityRawId -> prevBase))
    val currState: GameState = baseState.copy(entities = IntMap(EntityRawId -> currBase))
    val frame: RenderFrame = RenderFrame(prevState, currState, TickStartNanos)

    val (ix, iy) = Interpolation.interpolatedPosition(EntityRawId, currBase, frame, 0.5)
    assertEqualsDouble(ix, 4.0, Tolerance)
    assertEqualsDouble(iy, 6.0, Tolerance)

  test("newly spawned entity falls back to its current position"):
    val currBase: EntityBase = EntityBase(testSpec, owner, Transform(Vec2.fromInts(9, 3), Fixed.Zero, radius))
    val baseState: GameState = GameState.initial(1L, Vector.empty)
    val currState: GameState = baseState.copy(entities = IntMap(EntityRawId -> currBase))
    val frame: RenderFrame = RenderFrame(baseState, currState, TickStartNanos)

    val (ix, iy) = Interpolation.interpolatedPosition(EntityRawId, currBase, frame, 0.25)
    assertEqualsDouble(ix, 9.0, Tolerance)
    assertEqualsDouble(iy, 3.0, Tolerance)

  test("interpolatedProjectilePosition blends between ticks and falls back for new projectiles"):
    def projectileAt(x: Int, y: Int): Projectile =
      Projectile(
        id = EntityId(EntityRawId),
        owner = owner,
        position = Vec2.fromInts(x, y),
        targetPos = Vec2.fromInts(20, 20),
        targetId = None,
        speed = Fixed.fromInt(8),
        damage = Fixed.fromInt(10),
        splashRadius = Fixed.Zero,
      )
    end projectileAt
    val baseState: GameState = GameState.initial(1L, Vector.empty)
    val curr: Projectile = projectileAt(10, 4)
    val currState: GameState = baseState.copy(projectiles = IntMap(EntityRawId -> curr))
    val prevState: GameState = baseState.copy(projectiles = IntMap(EntityRawId -> projectileAt(6, 4)))

    val (ix, iy) =
      Interpolation.interpolatedProjectilePosition(EntityRawId, curr, RenderFrame(prevState, currState, 0L), 0.25)
    assertEqualsDouble(ix, 7.0, Tolerance)
    assertEqualsDouble(iy, 4.0, Tolerance)

    val (nx, ny) =
      Interpolation.interpolatedProjectilePosition(EntityRawId, curr, RenderFrame(baseState, currState, 0L), 0.25)
    assertEqualsDouble(nx, 10.0, Tolerance)
    assertEqualsDouble(ny, 4.0, Tolerance)

end InterpolationSuite
