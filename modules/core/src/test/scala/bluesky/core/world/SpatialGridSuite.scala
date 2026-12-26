package bluesky.core.world

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.{ EntityBase, EntityId, MovementLayer, PlayerId, Transform, UnitKindId, UnitSpec }
import munit.ScalaCheckSuite
import org.scalacheck.Gen
import org.scalacheck.Prop.*
import scala.collection.immutable.IntMap

final class SpatialGridSuite extends ScalaCheckSuite:

  private inline val MapSize = 32
  private inline val MaxEntities = 60
  private inline val MaxQueryRadius = 10

  private val defaultKind: UnitKindId = UnitKindId(1)
  private val defaultOwner: PlayerId = PlayerId(1)
  private val unitRadius: Fixed = Fixed.fromRatio(1L, 2L)
  private val defaultSpec: UnitSpec = UnitSpec(
    kind = defaultKind,
    name = "TestUnit",
    maxHp = Fixed.fromInt(50),
    moveSpeed = Fixed.fromInt(4),
    radius = unitRadius,
    supplyCost = 1,
    layer = MovementLayer.Ground,
  )

  private val genEntities: Gen[IntMap[EntityBase]] =
    for
      count <- Gen.choose(0, MaxEntities)
      coords <- Gen.listOfN(
        count,
        for
          x <- Gen.choose(0, MapSize * 4 - 1)
          y <- Gen.choose(0, MapSize * 4 - 1)
        yield Vec2(Fixed.fromRatio(x.toLong, 4L), Fixed.fromRatio(y.toLong, 4L)),
      )
    yield coords.zipWithIndex.foldLeft(IntMap.empty[EntityBase]):
      case (acc, (pos, idx)) =>
        val id: Int = idx + 1
        acc.updated(id, EntityBase(defaultSpec, defaultOwner, Transform(pos, Fixed.Zero, unitRadius)))

  private val genQuery: Gen[(Vec2, Fixed)] =
    for
      x <- Gen.choose(0, MapSize)
      y <- Gen.choose(0, MapSize)
      r <- Gen.choose(0, MaxQueryRadius)
    yield (Vec2.fromInts(x, y), Fixed.fromInt(r))

  test("empty grid returns empty results"):
    assertEquals(SpatialGrid.Empty.queryRadius(Vec2.Zero, Fixed.fromInt(5), IntMap.empty), Vector.empty)

  test("queryRadius finds entities across cell boundaries and includes entity radius"):
    val e1: EntityBase = EntityBase(defaultSpec, defaultOwner, Transform(Vec2.fromInts(3, 3), Fixed.Zero, unitRadius))
    val e2: EntityBase = EntityBase(defaultSpec, defaultOwner, Transform(Vec2.fromInts(5, 3), Fixed.Zero, unitRadius))
    val e3: EntityBase = EntityBase(defaultSpec, defaultOwner, Transform(Vec2.fromInts(20, 20), Fixed.Zero, unitRadius))
    val entities: IntMap[EntityBase] = IntMap(1 -> e1, 2 -> e2, 3 -> e3)

    val grid: SpatialGrid = SpatialGrid.build(MapSize, MapSize, entities)
    val hits: Vector[EntityId] = grid.queryRadius(Vec2.fromInts(4, 3), Fixed.One, entities)
    assertEquals(hits, Vector(EntityId(1), EntityId(2)))

  test("equals and hashCode distinguish different cell distributions of the same entity IDs"):
    def entityAt(x: Int, y: Int): EntityBase =
      EntityBase(defaultSpec, defaultOwner, Transform(Vec2.fromInts(x, y), Fixed.Zero, unitRadius))
    end entityAt

    val bothInCell0: SpatialGrid = SpatialGrid.build(MapSize, MapSize, IntMap(1 -> entityAt(1, 1), 2 -> entityAt(2, 1)))
    val bothInCell0Copy: SpatialGrid =
      SpatialGrid.build(MapSize, MapSize, IntMap(1 -> entityAt(1, 1), 2 -> entityAt(2, 1)))
    val splitAcrossCells: SpatialGrid =
      SpatialGrid.build(MapSize, MapSize, IntMap(1 -> entityAt(1, 1), 2 -> entityAt(5, 1)))
    val shiftedSingleCell: SpatialGrid =
      SpatialGrid.build(MapSize, MapSize, IntMap(1 -> entityAt(5, 1), 2 -> entityAt(6, 1)))

    assertEquals(bothInCell0, bothInCell0Copy)
    assertEquals(bothInCell0.hashCode(), bothInCell0Copy.hashCode())
    assertNotEquals(bothInCell0, splitAcrossCells)
    assertNotEquals(bothInCell0.hashCode(), splitAcrossCells.hashCode())
    assertNotEquals(bothInCell0, shiftedSingleCell)
    assertNotEquals(bothInCell0.hashCode(), shiftedSingleCell.hashCode())

  property("SpatialGrid.queryRadius matches brute-force scan in exact ascending EntityId order"):
    forAll(genEntities, genQuery):
      case (entities, (center, radius)) =>
        val grid: SpatialGrid = SpatialGrid.build(MapSize, MapSize, entities)
        val gridHits: Vector[EntityId] = grid.queryRadius(center, radius, entities)
        val bruteForceHits: Vector[EntityId] =
          entities.iterator
            .collect:
              case (id, base)
                  if base.transform.position.distanceSquaredTo(center) <= (radius + base.transform.radius).squared =>
                EntityId(id)
            .toVector
        assertEquals(gridHits, bruteForceHits)

  property("SpatialGrid.foreachInRadius visits exact same entities and squared distances as brute-force scan"):
    forAll(genEntities, genQuery):
      case (entities, (center, radius)) =>
        val grid: SpatialGrid = SpatialGrid.build(MapSize, MapSize, entities)
        val visited = Vector.newBuilder[(Int, Fixed)]
        grid.foreachInRadius(center, radius, entities): (rawId, base, distSq) =>
          assertEquals(entities.get(rawId), Some(base))
          visited += (rawId -> distSq)
        val sortedVisited: Vector[(Int, Fixed)] = visited.result().sortBy(_._1)
        val expected: Vector[(Int, Fixed)] =
          entities.iterator
            .collect:
              case (id, base)
                  if base.transform.position.distanceSquaredTo(center) <= (radius + base.transform.radius).squared =>
                (id, base.transform.position.distanceSquaredTo(center))
            .toVector
        assertEquals(sortedVisited, expected)

end SpatialGridSuite
