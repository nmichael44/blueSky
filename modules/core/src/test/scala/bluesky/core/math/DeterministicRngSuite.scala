package bluesky.core.math

import munit.ScalaCheckSuite
import org.scalacheck.Gen
import org.scalacheck.Prop.*

final class DeterministicRngSuite extends ScalaCheckSuite:

  private inline val SequenceLength = 50
  private inline val MaxBound = 10_000

  test("nextIntBounded rejects non-positive bounds"):
    val rng: DeterministicRng = DeterministicRng.fromSeed(42L)
    intercept[IllegalArgumentException](rng.nextIntBounded(0))
    intercept[IllegalArgumentException](rng.nextIntBounded(-5))

  test("fork produces deterministic distinct streams for different salts"):
    val base: DeterministicRng = DeterministicRng.fromSeed(12345L)
    val forkA1: DeterministicRng = base.fork(1L)
    val forkA2: DeterministicRng = base.fork(1L)
    val forkB: DeterministicRng = base.fork(2L)
    assertEquals(forkA1.nextLong, forkA2.nextLong)
    assertNotEquals(forkA1.nextLong._1, forkB.nextLong._1)

  property("identical seeds produce identical sequences"):
    forAll: (seed: Long) =>
      val seq1: Vector[Long] = drawLongs(DeterministicRng.fromSeed(seed), SequenceLength)
      val seq2: Vector[Long] = drawLongs(DeterministicRng.fromSeed(seed), SequenceLength)
      assertEquals(seq1, seq2)

  property("nextIntBounded always returns values in [0, bound)"):
    forAll(Gen.choose(Long.MinValue, Long.MaxValue), Gen.choose(1, MaxBound)): (seed: Long, bound: Int) =>
      val (value, _) = DeterministicRng.fromSeed(seed).nextIntBounded(bound)
      assert(value >= 0 && value < bound)

  property("nextFixedUnit always returns values in [0, 1)"):
    forAll: (seed: Long) =>
      val (value, _) = DeterministicRng.fromSeed(seed).nextFixedUnit
      assert(value >= Fixed.Zero && value < Fixed.One)

  private def drawLongs(initial: DeterministicRng, count: Int): Vector[Long] =
    val builder = Vector.newBuilder[Long]
    var rng: DeterministicRng = initial
    var i: Int = 0
    while i < count do
      val (v, next) = rng.nextLong
      builder += v
      rng = next
      i += 1
    builder.result()
  end drawLongs

end DeterministicRngSuite
