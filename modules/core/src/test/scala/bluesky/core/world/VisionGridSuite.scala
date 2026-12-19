package bluesky.core.world

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.*
import munit.FunSuite
import scala.collection.immutable.IntMap

final class VisionGridSuite extends FunSuite:
  private inline val ExpectedUnitSpecArity = 20

  private val player1: PlayerId = PlayerId(1)
  private val kindA: UnitKindId = UnitKindId(1)
  private val kindB: UnitKindId = UnitKindId(2)
  private val kindFracA: UnitKindId = UnitKindId(3)
  private val kindFracB: UnitKindId = UnitKindId(4)
  private val kindLargeA: UnitKindId = UnitKindId(5)
  private val kindLargeB: UnitKindId = UnitKindId(6)
  private val kindBlind: UnitKindId = UnitKindId(7)

  private def specWithSight(kind: UnitKindId, sight: Fixed): UnitSpec =
    UnitSpec(
      kind = kind,
      name = s"Unit-${kind.value}",
      maxHp = Fixed.fromInt(50),
      moveSpeed = Fixed.fromInt(4),
      radius = Fixed.Half,
      supplyCost = 1,
      layer = MovementLayer.Ground,
      sightRange = sight,
    )
  end specWithSight

  test("GameRules.fromSpecs shares sightMask IArray instances across unit types with equal sightRange"):
    val fracSight: Fixed = Fixed.fromRatio(15L, 2L) // 7.5
    val largeSight: Fixed = Fixed.fromInt(24)
    val rules1: GameRules = GameRules.fromSpecs(
      Seq(
        specWithSight(kindA, Fixed.fromInt(8)),
        specWithSight(kindB, Fixed.fromInt(8)),
        specWithSight(kindFracA, fracSight),
        specWithSight(kindFracB, fracSight),
        specWithSight(kindLargeA, largeSight),
        specWithSight(kindLargeB, largeSight),
        specWithSight(kindBlind, Fixed.Zero),
      ),
    )
    val rules2: GameRules = GameRules.fromSpecs(Seq(specWithSight(kindA, Fixed.fromInt(8))))

    val maskA: AnyRef = rules1.specOf(kindA).get.sightMask.asInstanceOf[AnyRef]
    val maskB: AnyRef = rules1.specOf(kindB).get.sightMask.asInstanceOf[AnyRef]
    val maskA2: AnyRef = rules2.specOf(kindA).get.sightMask.asInstanceOf[AnyRef]
    assert(maskA eq maskB)
    assert(maskA eq maskA2)

    val maskFracA: AnyRef = rules1.specOf(kindFracA).get.sightMask.asInstanceOf[AnyRef]
    val maskFracB: AnyRef = rules1.specOf(kindFracB).get.sightMask.asInstanceOf[AnyRef]
    assert(maskFracA eq maskFracB)

    val maskLargeA: AnyRef = rules1.specOf(kindLargeA).get.sightMask.asInstanceOf[AnyRef]
    val maskLargeB: AnyRef = rules1.specOf(kindLargeB).get.sightMask.asInstanceOf[AnyRef]
    assert(maskLargeA eq maskLargeB)

    assert(rules1.specOf(kindBlind).get.sightMask.isEmpty)

  test("UnitSpec custom equals/hashCode compares sightMask by value and covers all fields"):
    // Guard against adding a new UnitSpec field without updating UnitSpec.equals / hashCode
    assertEquals(UnitSpec.Resource.productArity, ExpectedUnitSpecArity)

    val largeSight: Fixed = Fixed.fromInt(24)
    val s1: UnitSpec = specWithSight(kindA, largeSight)
    val s2: UnitSpec = specWithSight(kindA, largeSight)
    assert(!(s1.sightMask.asInstanceOf[AnyRef] eq s2.sightMask.asInstanceOf[AnyRef]))
    assertEquals(s1, s2)
    assertEquals(s1.hashCode(), s2.hashCode())

    val different: UnitSpec = specWithSight(kindA, Fixed.fromInt(25))
    assertNotEquals(s1, different)

  test("VisionGrid.update matches exact tile-centered Euclidean circle for integer, fractional, and large radii"):
    val mapSize: Int = 50
    val centerX: Int = 25
    val centerY: Int = 25
    val radii: Vector[Fixed] = Vector(
      Fixed.fromInt(5),
      Fixed.fromRatio(7L, 2L), // 3.5
      Fixed.fromInt(20),
      Fixed.Half, // 0.5 -> only unit's own tile
    )

    radii.foreach: sight =>
      val spec: UnitSpec = specWithSight(kindA, sight)
      val unitPos: Vec2 = Vec2(Fixed.fromInt(centerX) + Fixed.Half, Fixed.fromInt(centerY) + Fixed.Half)
      val entities: IntMap[EntityBase] = IntMap(
        1 -> EntityBase(spec, player1, Transform(unitPos, Fixed.Zero, Fixed.Half)),
      )
      val grid: VisionGrid = VisionGrid.update(None, mapSize, mapSize, player1, entities)
      val rSq: Fixed = sight.squared

      for
        ty <- 0 until mapSize
        tx <- 0 until mapSize
      do
        val dx: Long = (tx - centerX).toLong
        val dy: Long = (ty - centerY).toLong
        val expectedVisible: Boolean = Fixed.fromLong(dx * dx + dy * dy) <= rSq
        assertEquals(
          grid.isVisible(tx, ty),
          expectedVisible,
          s"Mismatch at ($tx,$ty) for sight=$sight",
        )

  test("VisionGrid.update clamps cleanly at map corners and demotes Visible to Shroud"):
    val mapSize: Int = 12
    val spec: UnitSpec = specWithSight(kindA, Fixed.fromInt(4))
    val cornerUnits: IntMap[EntityBase] = IntMap(
      1 -> EntityBase(spec, player1, Transform(Vec2.fromInts(0, 0), Fixed.Zero, Fixed.Half)),
      2 -> EntityBase(spec, player1, Transform(Vec2.fromInts(mapSize - 1, mapSize - 1), Fixed.Zero, Fixed.Half)),
    )
    val first: VisionGrid = VisionGrid.update(None, mapSize, mapSize, player1, cornerUnits)
    assertEquals(first.visibilityAt(0, 0), VisionGrid.Visible)
    assertEquals(first.visibilityAt(4, 0), VisionGrid.Visible)
    assertEquals(first.visibilityAt(mapSize - 1, mapSize - 1), VisionGrid.Visible)
    assertEquals(first.visibilityAt(6, 6), VisionGrid.Unexplored)

    val second: VisionGrid = VisionGrid.update(Some(first), mapSize, mapSize, player1, IntMap.empty)
    assertEquals(second.visibilityAt(0, 0), VisionGrid.Shroud)
    assertEquals(second.visibilityAt(mapSize - 1, mapSize - 1), VisionGrid.Shroud)
    assertEquals(second.visibilityAt(6, 6), VisionGrid.Unexplored)

end VisionGridSuite
