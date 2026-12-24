package bluesky.core.math

/** Pure, deterministic SplitMix64 PRNG stored inside `GameState`, backed by an unboxed `Long`.
  *
  * Every operation returns `(value, nextRng)` with zero side effects and bit-identical results across JVMs.
  *
  * Both elements are primitives at runtime, so the compiler can build an unboxed `Tuple2`. Scala 3.10 only does so when
  * the elements are plain `val`s: with a call inside the tuple, as in `(mix(s), s)`, it boxes both. Therefore, each
  * operation stores its results in `val`s first, until https://github.com/scala/scala3/issues/19181 is fixed.
  */
opaque type DeterministicRng = Long

object DeterministicRng:
  private inline val Gamma = 0x9e3779b97f4a7c15L
  private inline val Mul1 = 0xbf58476d1ce4e5b9L
  private inline val Mul2 = 0x94d049bb133111ebL
  private inline val Shift1 = 30
  private inline val Shift2 = 27
  private inline val Shift3 = 31
  private inline val IntShift = 32
  private inline val UnitFixedShift = 48
  private inline val UnsignedIntRange = 1L << 32

  def fromSeed(seed: Long): DeterministicRng = seed

  given CanEqual[DeterministicRng, DeterministicRng] = CanEqual.derived

  extension (rng: DeterministicRng)
    def state: Long = rng

    def nextLong: (Long, DeterministicRng) =
      val nextState: Long = rng + Gamma
      val value: Long = mix(nextState)
      (value, nextState)
    end nextLong

    def nextInt: (Int, DeterministicRng) =
      val nextState: Long = rng + Gamma
      val value: Int = (mix(nextState) >>> IntShift).toInt
      (value, nextState)
    end nextInt

    /** Unbiased random `Int` in `[0, bound)`. Throws `IllegalArgumentException` if `bound <= 0`. */
    def nextIntBounded(bound: Int): (Int, DeterministicRng) =
      if bound <= 0 then throw IllegalArgumentException(s"bound must be positive, got: $bound")
      else
        val boundLong: Long = bound.toLong
        val threshold: Long = (UnsignedIntRange - boundLong) % boundLong
        var currentState: Long = rng
        var candidate: Long = 0L
        var done: Boolean = false
        while !done do
          currentState += Gamma
          val unsigned32: Long = mix(currentState) >>> IntShift
          if unsigned32 >= threshold then
            candidate = unsigned32 % boundLong
            done = true
        val value: Int = candidate.toInt
        val nextState: Long = currentState
        (value, nextState)
    end nextIntBounded

    /** Uniform random `Fixed` in `[0, 1)`. */
    def nextFixedUnit: (Fixed, DeterministicRng) =
      val nextState: Long = rng + Gamma
      val value: Fixed = Fixed.fromRaw(mix(nextState) >>> UnitFixedShift)
      (value, nextState)
    end nextFixedUnit

    def nextBoolean: (Boolean, DeterministicRng) =
      val nextState: Long = rng + Gamma
      val value: Boolean = (mix(nextState) & 1L) == 0L
      (value, nextState)
    end nextBoolean

    /** Derives an independent deterministic RNG stream from this state and a salt. */
    def fork(salt: Long): DeterministicRng =
      mix((rng ^ salt) + Gamma)
    end fork
  end extension

  /** SplitMix64 output function. */
  private def mix(state: Long): Long =
    val z1: Long = (state ^ (state >>> Shift1)) * Mul1
    val z2: Long = (z1 ^ (z1 >>> Shift2)) * Mul2
    z2 ^ (z2 >>> Shift3)
  end mix
end DeterministicRng
