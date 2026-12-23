package bluesky.core.math

/** Shared by the hand-written `hashCode`s in `core`. `StateHash` has its own 64-bit scheme. */
object HashCodes:
  /** Multiplier that combines the hash of one field or element with the next, as in `java.util.Arrays.hashCode`. */
  inline val HashPrime = 31
end HashCodes
