package bluesky.core.math

/** Pure, deterministic SplitMix64 PRNG stored inside `GameState`.
  *
  * Every operation returns `(value, nextRng)` with zero side effects and bit-identical results across JVMs.
  */
final case class DeterministicRng(state: Long) derives CanEqual:
  import DeterministicRng.*

  def nextLong: (Long, DeterministicRng) =
    val nextState: Long = state + Gamma
    var z: Long = nextState
    z = (z ^ (z >>> Shift1)) * Mul1
    z = (z ^ (z >>> Shift2)) * Mul2
    val value: Long = z ^ (z >>> Shift3)
    (value, DeterministicRng(nextState))
  end nextLong

  def nextInt: (Int, DeterministicRng) =
    val (raw, nextRng) = nextLong
    ((raw >>> IntShift).toInt, nextRng)
  end nextInt

  /** Unbiased random `Int` in `[0, bound)`. Throws `IllegalArgumentException` if `bound <= 0`. */
  def nextIntBounded(bound: Int): (Int, DeterministicRng) =
    if bound <= ZeroInt then throw IllegalArgumentException(s"bound must be positive, got: $bound")
    else
      val boundLong: Long = bound.toLong
      val threshold: Long = (UnsignedIntRange - boundLong) % boundLong
      var rng: DeterministicRng = this
      var candidate: Long = ZeroLong
      var done: Boolean = false
      while !done do
        val (raw, nextRng) = rng.nextLong
        rng = nextRng
        val unsigned32: Long = raw >>> IntShift
        if unsigned32 >= threshold then
          candidate = unsigned32 % boundLong
          done = true
      (candidate.toInt, rng)
  end nextIntBounded

  /** Uniform random `Fixed` in `[0, 1)`. */
  def nextFixedUnit: (Fixed, DeterministicRng) =
    val (raw, nextRng) = nextLong
    val fractionalRaw: Long = raw >>> UnitFixedShift
    (Fixed.fromRaw(fractionalRaw), nextRng)
  end nextFixedUnit

  def nextBoolean: (Boolean, DeterministicRng) =
    val (raw, nextRng) = nextLong
    ((raw & LowBitMask) == ZeroLong, nextRng)
  end nextBoolean

  /** Derives an independent deterministic RNG stream from this state and a salt. */
  def fork(salt: Long): DeterministicRng =
    val (mixed, _) = DeterministicRng(state ^ salt).nextLong
    DeterministicRng(mixed)
  end fork

end DeterministicRng

object DeterministicRng:
  private inline val Gamma = 0x9e3779b97f4a7c15L
  private inline val Mul1 = 0xbf58476d1ce4e5b9L
  private inline val Mul2 = 0x94d049bb133111ebL
  private inline val Shift1 = 30
  private inline val Shift2 = 27
  private inline val Shift3 = 31
  private inline val IntShift = 32
  private inline val UnitFixedShift = 48
  private inline val LowBitMask = 1L
  private inline val ZeroInt = 0
  private inline val ZeroLong = 0L
  private inline val UnsignedIntRange = 1L << 32

  def fromSeed(seed: Long): DeterministicRng = DeterministicRng(seed)
end DeterministicRng
