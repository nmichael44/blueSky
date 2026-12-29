package bluesky.core.world

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.{ EntityBase, PlayerId, Transform, UnitKinds, UnitSpec }
import bluesky.core.scenario.StandardUnits
import munit.ScalaCheckSuite
import org.scalacheck.Gen
import org.scalacheck.Prop.*
import scala.collection.immutable.IntMap

final class NearbyEntitiesSuite extends ScalaCheckSuite:
  private inline val MapSize = 32
  private inline val MaxEntities = 60
  private inline val MaxQueryRadius = 10
  private inline val IdStep = 7
  private inline val StepsPerTile = 8

  private type Visit = (Int, EntityBase, Fixed)

  private val spec: UnitSpec = StandardUnits.Specs(UnitKinds.Marine.value)
  // Neutral, some usual players, and some around the highest id with a bit of its own.
  private val owners: Vector[PlayerId] = Vector(0, 1, 2, 30, 31, 32).map(PlayerId(_))
  private val radii: Vector[Fixed] =
    Vector(Fixed.fromRatio(3L, 8L), Fixed.fromRatio(3L, 4L), Fixed.fromRatio(3L, 2L))

  private val genPosition: Gen[Vec2] =
    for
      x <- Gen.choose(0, MapSize * StepsPerTile)
      y <- Gen.choose(0, MapSize * StepsPerTile)
    yield Vec2(Fixed.fromRatio(x.toLong, StepsPerTile.toLong), Fixed.fromRatio(y.toLong, StepsPerTile.toLong))

  private val genEntity: Gen[EntityBase] =
    for
      position <- genPosition
      owner <- Gen.oneOf(owners)
      radius <- Gen.oneOf(radii)
    yield EntityBase(spec, owner, Transform(position, Fixed.Zero, radius))

  private val genEntities: Gen[IntMap[EntityBase]] =
    for
      count <- Gen.choose(0, MaxEntities)
      ids <- Gen.pick(count, 1 to MaxEntities)
      bases <- Gen.listOfN(count, genEntity)
    yield IntMap.from(ids.map(_ * IdStep).zip(bases))

  private val genQuery: Gen[(Vec2, Fixed)] =
    for
      center <- genPosition
      radius <- Gen.choose(0, MaxQueryRadius)
    yield (center, Fixed.fromInt(radius))

  private def visitsOf(query: SpatialGrid.RadiusVisitor => Unit): Vector[Visit] =
    val visits = Vector.newBuilder[Visit]
    query((rawId, base, distSq) => visits += ((rawId, base, distSq)))
    visits.result()
  end visitsOf

  property("foreachInRadius visits the same as SpatialGrid, though entities moved, died and spawned since"):
    forAll(genEntities, genEntities, genQuery):
      case (before, now, (center, radius)) =>
        val grid: SpatialGrid = SpatialGrid.build(MapSize, MapSize, before)
        val nearby: NearbyEntities = NearbyEntities.of(grid, now)
        assertEquals(
          visitsOf(nearby.foreachInRadius(center, radius)(_)),
          visitsOf(grid.foreachInRadius(center, radius, now)(_)),
        )

  property("foreachEnemyInRadius visits the same as foreachInRadius without own and neutral entities"):
    forAll(genEntities, genQuery, Gen.oneOf(owners)):
      case (entities, (center, radius), owner) =>
        val nearby: NearbyEntities = NearbyEntities.of(SpatialGrid.build(MapSize, MapSize, entities), entities)
        val all: Vector[Visit] = visitsOf(nearby.foreachInRadius(center, radius)(_))
        assertEquals(
          visitsOf(nearby.foreachEnemyInRadius(owner, center, radius)(_)),
          all.filter((_, base, _) => base.owner != owner && !base.owner.isNeutral),
        )

  test("nothing is visited without a grid, without entities, or with a negative radius"):
    val center: Vec2 = Vec2.fromInts(4, 4)
    val entities: IntMap[EntityBase] =
      IntMap(1 -> EntityBase(spec, PlayerId(1), Transform(center, Fixed.Zero, spec.radius)))
    val grid: SpatialGrid = SpatialGrid.build(MapSize, MapSize, entities)

    assertEquals(visitsOf(NearbyEntities.of(grid, entities).foreachInRadius(center, Fixed.One)(_)).size, 1)
    assertEquals(visitsOf(NearbyEntities.of(grid, entities).foreachInRadius(center, -Fixed.One)(_)), Vector.empty)
    assertEquals(visitsOf(NearbyEntities.of(grid, IntMap.empty).foreachInRadius(center, Fixed.One)(_)), Vector.empty)
    assertEquals(
      visitsOf(NearbyEntities.of(SpatialGrid.Empty, entities).foreachInRadius(center, Fixed.One)(_)),
      Vector.empty,
    )
end NearbyEntitiesSuite
