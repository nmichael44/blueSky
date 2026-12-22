package bluesky.ui

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.*
import bluesky.core.world.{ StaticMap, VisionGrid }
import munit.FunSuite
import scala.collection.immutable.IntMap

final class FogFilterSuite extends FunSuite:

  private inline val MapSize = 10
  private inline val SightTiles = 2

  private val p1: PlayerId = PlayerId(1)
  private val spec: UnitSpec = UnitSpec(
    UnitKinds.Marine,
    "Marine",
    Fixed.fromInt(45),
    Fixed.fromInt(4),
    Fixed.Half,
    1,
    MovementLayer.Ground,
    sightRange = Fixed.fromInt(SightTiles),
  )

  /** Spotter first at (1, 1), then moved to (5, 5): (5, 5) Visible, (1, 1) Shroud, (9, 9) Unexplored. */
  private val vision: VisionGrid =
    val map: StaticMap = StaticMap.open(MapSize, MapSize)
    def spotterAt(x: Int, y: Int): IntMap[EntityBase] =
      IntMap(1 -> EntityBase(spec, p1, Transform(Vec2.fromInts(x, y), Fixed.Zero, Fixed.Half)))
    end spotterAt
    val first: VisionGrid = VisionGrid.update(None, map, p1, spotterAt(1, 1))
    VisionGrid.update(Some(first), map, p1, spotterAt(5, 5))

  test("disabled fog (None) shows every point"):
    assert(FogFilter.isPointVisible(None, 9.5, 9.5))
    assert(FogFilter.isSegmentVisible(None, 9.5, 9.5, 0.5, 0.5))

  test("only currently Visible tiles pass; Shroud and Unexplored are hidden"):
    assert(FogFilter.isPointVisible(Some(vision), 5.5, 5.5))
    assert(!FogFilter.isPointVisible(Some(vision), 1.5, 1.5))
    assert(!FogFilter.isPointVisible(Some(vision), 9.5, 9.5))

  test("segments show when either endpoint is visible and hide when both are fogged"):
    assert(FogFilter.isSegmentVisible(Some(vision), 9.5, 9.5, 5.5, 5.5))
    assert(FogFilter.isSegmentVisible(Some(vision), 5.5, 5.5, 1.5, 1.5))
    assert(!FogFilter.isSegmentVisible(Some(vision), 1.5, 1.5, 9.5, 9.5))

  test("points outside the map are treated as not visible"):
    assert(!FogFilter.isPointVisible(Some(vision), -3.0, 5.5))
    assert(!FogFilter.isPointVisible(Some(vision), 5.5, MapSize + 2.0))

end FogFilterSuite
