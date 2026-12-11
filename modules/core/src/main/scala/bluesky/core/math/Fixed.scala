package bluesky.core.math

/** 48.16 signed fixed-point number backed by an unboxed `Long`.
  *
  * Provides 100% bit-identical arithmetic across CPUs and JVMs (immune to FPU / JIT FMA differences).
  * Resolution is 1 / 65536 (~0.00001526); integer range is [-140_737_488_355_328, +140_737_488_355_327].
  */
opaque type Fixed = Long

object Fixed:
  private inline val FractionalBits = 16
  private inline val IntegerBits = 64 - FractionalBits
  private inline val Scale = 1L << FractionalBits
  private inline val ScaleDouble = 65536.0
  private inline val FractionMask = Scale - 1L
  private inline val HalfRaw = Scale >>> 1
  private inline val ZeroRaw = 0L
  private inline val OneRaw = Scale
  private inline val NegOneRaw = -Scale
  private inline val EpsilonRaw = 1L
  private inline val DivFastMax = Long.MaxValue >> FractionalBits
  private inline val DivFastMin = Long.MinValue >> FractionalBits
  private inline val SqrtFastMax = Long.MaxValue >> FractionalBits
  private inline val SqrtInitShift = 62
  private inline val SqrtStepShift = 2
  private inline val SqrtOneBit = 1L
  private inline val ShiftOne = 1
  private inline val OneLong = 1L
  private val BigOne: BigInt = BigInt(1)

  val Zero: Fixed = ZeroRaw
  val One: Fixed = OneRaw
  val Half: Fixed = HalfRaw
  val NegOne: Fixed = NegOneRaw
  val Epsilon: Fixed = EpsilonRaw
  val MaxValue: Fixed = Long.MaxValue
  val MinValue: Fixed = Long.MinValue

  def fromRaw(raw: Long): Fixed = raw

  def fromInt(value: Int): Fixed = value.toLong << FractionalBits

  def fromLong(value: Long): Fixed = value << FractionalBits

  def fromRatio(numerator: Long, denominator: Long): Fixed =
    if denominator == ZeroRaw then throw ArithmeticException("Fixed.fromRatio: division by zero")
    else if numerator >= DivFastMin && numerator <= DivFastMax then (numerator << FractionalBits) / denominator
    else ((BigInt(numerator) << FractionalBits) / BigInt(denominator)).toLong
  end fromRatio

  def min(a: Fixed, b: Fixed): Fixed =
    if a <= b then a else b
  end min

  def max(a: Fixed, b: Fixed): Fixed =
    if a >= b then a else b
  end max

  given CanEqual[Fixed, Fixed] = CanEqual.derived
  given Ordering[Fixed] = Ordering.Long

  extension (a: Fixed)
    def raw: Long = a

    def +(b: Fixed): Fixed = a + b
    def -(b: Fixed): Fixed = a - b
    def unary_- : Fixed = -a

    def *(b: Fixed): Fixed = mul(a, b)

    def /(b: Fixed): Fixed = div(a, b)

    def divOption(b: Fixed): Option[Fixed] =
      if b == ZeroRaw then None else Some(div(a, b))
    end divOption

    def <(b: Fixed): Boolean = a < b
    def <=(b: Fixed): Boolean = a <= b
    def >(b: Fixed): Boolean = a > b
    def >=(b: Fixed): Boolean = a >= b

    def abs: Fixed =
      if a < ZeroRaw then -a else a
    end abs

    def isZero: Boolean = a == ZeroRaw
    def isPositive: Boolean = a > ZeroRaw
    def isNegative: Boolean = a < ZeroRaw

    def clamp(low: Fixed, high: Fixed): Fixed =
      if a < low then low
      else if a > high then high
      else a
    end clamp

    def squared: Fixed = mul(a, a)

    /** Deterministic fixed-point square root. Throws `IllegalArgumentException` for negative inputs. */
    def sqrt: Fixed =
      if a < ZeroRaw then throw IllegalArgumentException(s"Fixed.sqrt of negative value: $a")
      else if a == ZeroRaw then ZeroRaw
      else if a <= SqrtFastMax then isqrtLong(a << FractionalBits)
      else isqrtBigInt(BigInt(a) << FractionalBits)
    end sqrt

    /** Truncates toward zero. */
    def toInt: Int = (a / Scale).toInt

    /** Truncates toward negative infinity (floor). */
    def floorInt: Int = (a >> FractionalBits).toInt

    /** Rounds toward positive infinity (ceil). */
    def ceilInt: Int =
      val floored: Long = a >> FractionalBits
      if (a & FractionMask) == ZeroRaw then floored.toInt
      else (floored + OneLong).toInt
    end ceilInt

    /** Rounds to nearest integer (half up). */
    def roundInt: Int = ((a + HalfRaw) >> FractionalBits).toInt

    /** For rendering and debugging display ONLY — never use inside simulation logic. */
    def toDouble: Double = a.toDouble / ScaleDouble
  end extension

  private def mul(a: Long, b: Long): Long =
    val hi: Long = java.lang.Math.multiplyHigh(a, b)
    val lo: Long = a * b
    (hi << IntegerBits) | (lo >>> FractionalBits)
  end mul

  private def div(a: Long, b: Long): Long =
    if b == ZeroRaw then throw ArithmeticException("Fixed division by zero")
    else if a >= DivFastMin && a <= DivFastMax then (a << FractionalBits) / b
    else ((BigInt(a) << FractionalBits) / BigInt(b)).toLong
  end div

  /** Exact integer square root for non-negative `Long` using binary digit-by-digit algorithm. */
  private def isqrtLong(n: Long): Long =
    var remaining: Long = n
    var result: Long = ZeroRaw
    var bit: Long = SqrtOneBit << SqrtInitShift

    while bit > remaining do bit >>>= SqrtStepShift

    while bit != ZeroRaw do
      val candidate: Long = result + bit
      if remaining >= candidate then
        remaining -= candidate
        result = (result >>> ShiftOne) + bit
      else result >>>= ShiftOne
      bit >>>= SqrtStepShift

    result
  end isqrtLong

  private def isqrtBigInt(n: BigInt): Long =
    var x: BigInt = BigOne << ((n.bitLength + ShiftOne) >> ShiftOne)
    var y: BigInt = (x + n / x) >> ShiftOne
    while y < x do
      x = y
      y = (x + n / x) >> ShiftOne
    x.toLong
  end isqrtBigInt

end Fixed
