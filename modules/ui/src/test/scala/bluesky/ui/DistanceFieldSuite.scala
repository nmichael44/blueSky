package bluesky.ui

import munit.ScalaCheckSuite
import org.scalacheck.Gen
import org.scalacheck.Prop.*

final class DistanceFieldSuite extends ScalaCheckSuite:
  private inline val Tol = 1e-4
  private inline val Limit = 3.0f

  /** A small grid and which of its cells belong to the set. */
  private final case class Grid(width: Int, height: Int, members: Vector[Boolean])

  private val grids: Gen[Grid] =
    for
      width <- Gen.choose(1, 12)
      height <- Gen.choose(1, 12)
      share <- Gen.oneOf(0.05, 0.3, 0.8)
      members <- Gen.listOfN(width * height, Gen.prob(share))
    yield Grid(width, height, members.toVector)

  private def distanceBetween(a: Int, b: Int, width: Int): Double =
    math.hypot((a % width - b % width).toDouble, (a / width - b / width).toDouble)
  end distanceBetween

  property("nearest finds the exact distance to the closest member, and a member that far away"):
    forAll(grids): grid =>
      val found: DistanceField.Nearest = DistanceField.nearest(grid.width, grid.height, grid.members)
      val members: Vector[Int] = grid.members.indices.filter(grid.members).toVector
      grid.members.indices.foreach: i =>
        members.map(distanceBetween(i, _, grid.width)).minOption match
          case None =>
            assertEquals(found.indices(i), -1)
            assertEquals(found.distances(i), Float.MaxValue)
          case Some(expected) =>
            assertEqualsDouble(found.distances(i).toDouble, expected, Tol)
            assert(grid.members(found.indices(i)))
            assertEqualsDouble(distanceBetween(i, found.indices(i), grid.width), expected, Tol)

  test("nearest is zero everywhere when every cell is a member"):
    val found: DistanceField.Nearest = DistanceField.nearest(5, 4, _ => true)
    assert(found.distances.forall(_ == 0.0f))
    assertEquals(found.indices.toVector, (0 until 20).toVector)

  test("smoothSigned is negative inside, positive outside, zero at a straight border, and never beyond the limit"):
    val (width, height) = (20, 9)
    val toLeftHalf: DistanceField.Nearest = DistanceField.nearest(width, height, _ % width < 10)
    val signed: IArray[Float] = DistanceField.smoothSigned(toLeftHalf, width, height, Limit, blurRadius = 1)
    (0 until width * height).foreach: i =>
      if i % width < 10 then assert(signed(i) < 0.0f) else assert(signed(i) > 0.0f)
      assert(math.abs(signed(i)) <= Limit + Tol.toFloat)
    // The border lies halfway between the two middle columns
    assertEqualsDouble((signed(9) + signed(10)).toDouble, 0.0, Tol)
    assertEqualsDouble(signed(0).toDouble, -Limit.toDouble, Tol)
    assertEqualsDouble(signed(width - 1).toDouble, Limit.toDouble, Tol)

  test("smoothSigned stays at the limit for an empty and a full set"):
    def signedOf(member: Boolean): IArray[Float] =
      DistanceField.smoothSigned(DistanceField.nearest(6, 6, _ => member), 6, 6, Limit, blurRadius = 2)
    end signedOf
    signedOf(false).foreach(value => assertEqualsDouble(value.toDouble, Limit.toDouble, Tol))
    signedOf(true).foreach(value => assertEqualsDouble(value.toDouble, -Limit.toDouble, Tol))

  test("blurred keeps a level grid level, softens a peak evenly and leaves its input alone"):
    val level: IArray[Float] = IArray.fill(35)(1.25f)
    DistanceField.blurred(level, 7, 5, radius = 2).foreach(value => assertEqualsDouble(value.toDouble, 1.25, Tol))

    val center: Int = 4 * 9 + 4
    val peak: IArray[Float] = IArray.tabulate(81)(i => if i == center then 1.0f else 0.0f)
    val soft: IArray[Float] = DistanceField.blurred(peak, 9, 9, radius = 1)
    assert(soft(center) < 1.0f && soft.forall(_ <= soft(center)))
    assertEqualsDouble(soft(center - 1).toDouble, soft(center + 1).toDouble, Tol)
    assertEqualsDouble(soft(center - 9).toDouble, soft(center + 1).toDouble, Tol)
    assertEquals(peak(center), 1.0f)

end DistanceFieldSuite
