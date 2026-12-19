package bluesky.core.world

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.*
import munit.FunSuite
import scala.collection.immutable.IntMap

final class VisionGridSuite extends FunSuite:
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

  test("GameRules shares identical sight mask IArray instances across unit types with equal sightRange"):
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

    // Standard radii share the exact same IArray reference across unit types and across GameRules
    assert(rules1.sightMaskOf(kindA).asInstanceOf[AnyRef] eq rules1.sightMaskOf(kindB).asInstanceOf[AnyRef])
    assert(rules1.sightMaskOf(kindA).asInstanceOf[AnyRef] eq rules2.sightMaskOf(kindA).asInstanceOf[AnyRef])

    // Custom fractional and >16 radii also share the exact same IArray reference within GameRules
    assert(rules1.sightMaskOf(kindFracA).asInstanceOf[AnyRef] eq rules1.sightMaskOf(kindFracB).asInstanceOf[AnyRef])
    assert(rules1.sightMaskOf(kindLargeA).asInstanceOf[AnyRef] eq rules1.sightMaskOf(kindLargeB).asInstanceOf[AnyRef])

    // Zero sight yields empty mask
    assert(rules1.sightMaskOf(kindBlind).isEmpty)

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
      val rules: GameRules = GameRules.fromSpecs(Seq(specWithSight(kindA, sight)), StaticMap.open(mapSize, mapSize))
      val unitPos: Vec2 = Vec2(Fixed.fromInt(centerX) + Fixed.Half, Fixed.fromInt(centerY) + Fixed.Half)
      val entities: IntMap[EntityBase] = IntMap(
        1 -> EntityBase(kindA, player1, Transform(unitPos, Fixed.Zero, Fixed.Half)),
      )
      val grid: VisionGrid = VisionGrid.update(None, mapSize, mapSize, player1, entities, rules)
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
    val rules: GameRules =
      GameRules.fromSpecs(Seq(specWithSight(kindA, Fixed.fromInt(4))), StaticMap.open(mapSize, mapSize))
    val cornerUnits: IntMap[EntityBase] = IntMap(
      1 -> EntityBase(kindA, player1, Transform(Vec2.fromInts(0, 0), Fixed.Zero, Fixed.Half)),
      2 -> EntityBase(kindA, player1, Transform(Vec2.fromInts(mapSize - 1, mapSize - 1), Fixed.Zero, Fixed.Half)),
    )
    val first: VisionGrid = VisionGrid.update(None, mapSize, mapSize, player1, cornerUnits, rules)
    assertEquals(first.visibilityAt(0, 0), VisionGrid.Visible)
    assertEquals(first.visibilityAt(4, 0), VisionGrid.Visible)
    assertEquals(first.visibilityAt(mapSize - 1, mapSize - 1), VisionGrid.Visible)
    assertEquals(first.visibilityAt(6, 6), VisionGrid.Unexplored)

    val second: VisionGrid = VisionGrid.update(Some(first), mapSize, mapSize, player1, IntMap.empty, rules)
    assertEquals(second.visibilityAt(0, 0), VisionGrid.Shroud)
    assertEquals(second.visibilityAt(mapSize - 1, mapSize - 1), VisionGrid.Shroud)
    assertEquals(second.visibilityAt(6, 6), VisionGrid.Unexplored)

end VisionGridSuite
