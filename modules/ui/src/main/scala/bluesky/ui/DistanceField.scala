package bluesky.ui

/** Distances over a regular grid, used to give terrain drawn from square tiles smooth, curved outlines.
  *
  * All results are in grid cells. Runs in linear time (Felzenszwalb & Huttenlocher's lower envelope of parabolas).
  */
object DistanceField:
  private inline val Unreachable = 1e12
  private inline val BlurPasses = 3

  /** For every cell the Euclidean `distances` to the closest cell of a set, and the index of that cell (-1: empty set).
    */
  final class Nearest(val distances: IArray[Float], val indices: IArray[Int])

  def nearest(width: Int, height: Int, inSet: Int => Boolean): Nearest =
    val count: Int = width * height
    val squared: Array[Double] = Array.tabulate(count)(i => if inSet(i) then 0.0 else Unreachable)
    val source: Array[Int] = Array.tabulate(count)(i => if inSet(i) then i else -1)
    val longest: Int = math.max(width, height)
    val line: EnvelopeLine = new EnvelopeLine(longest)
    var x: Int = 0
    while x < width do
      line.run(squared, source, start = x, stride = width, length = height)
      x += 1
    var y: Int = 0
    while y < height do
      line.run(squared, source, start = y * width, stride = 1, length = width)
      y += 1
    val distances: Array[Float] = Array.tabulate(count): i =>
      if source(i) < 0 then Float.MaxValue else math.sqrt(squared(i)).toFloat
    new Nearest(IArray.unsafeFromArray(distances), IArray.unsafeFromArray(source))
  end nearest

  /** Distance to the border of the set that `toSet` leads to, negative inside it and limited to `limit`, blurred so
    * that steps become curves.
    */
  def smoothSigned(toSet: Nearest, width: Int, height: Int, limit: Float, blurRadius: Int): IArray[Float] =
    def inSet(i: Int): Boolean = toSet.distances(i) == 0.0f
    val toRest: IArray[Float] = nearest(width, height, i => !inSet(i)).distances
    val signed: Array[Float] = Array.tabulate(width * height): i =>
      Math.clamp(if inSet(i) then 0.5f - toRest(i) else toSet.distances(i) - 0.5f, -limit, limit)
    blur(signed, width, height, blurRadius)
    IArray.unsafeFromArray(signed)
  end smoothSigned

  /** Smoothed copy of a grid of `values`. */
  def blurred(values: IArray[Float], width: Int, height: Int, radius: Int): IArray[Float] =
    val copy: Array[Float] = Array.from(values)
    blur(copy, width, height, radius)
    IArray.unsafeFromArray(copy)
  end blurred

  /** Repeated box blur in place, which comes close to a Gaussian one. */
  private def blur(values: Array[Float], width: Int, height: Int, radius: Int): Unit =
    val scratch: Array[Float] = new Array[Float](math.max(width, height))
    var pass: Int = 0
    while pass < BlurPasses do
      var y: Int = 0
      while y < height do
        blurLine(values, scratch, y * width, 1, width, radius)
        y += 1
      var x: Int = 0
      while x < width do
        blurLine(values, scratch, x, width, height, radius)
        x += 1
      pass += 1
  end blur

  private def blurLine(
    values: Array[Float],
    scratch: Array[Float],
    start: Int,
    stride: Int,
    length: Int,
    radius: Int,
  ): Unit =
    def at(i: Int): Float = scratch(Math.clamp(i, 0, length - 1))
    var i: Int = 0
    while i < length do
      scratch(i) = values(start + i * stride)
      i += 1
    var sum: Double = 0.0
    i = -radius
    while i <= radius do
      sum += at(i)
      i += 1
    val share: Double = 1.0 / (2 * radius + 1)
    i = 0
    while i < length do
      values(start + i * stride) = (sum * share).toFloat
      sum += at(i + radius + 1) - at(i - radius)
      i += 1
  end blurLine

  /** Reusable buffers for the one-dimensional transform of a row or column. */
  private final class EnvelopeLine(maxLength: Int):
    private val f: Array[Double] = new Array[Double](maxLength)
    private val from: Array[Int] = new Array[Int](maxLength)
    private val apex: Array[Int] = new Array[Int](maxLength)
    private val border: Array[Double] = new Array[Double](maxLength + 1)

    def run(squared: Array[Double], source: Array[Int], start: Int, stride: Int, length: Int): Unit =
      var i: Int = 0
      while i < length do
        f(i) = squared(start + i * stride)
        from(i) = source(start + i * stride)
        i += 1

      var k: Int = 0
      apex(0) = 0
      border(0) = Double.NegativeInfinity
      border(1) = Double.PositiveInfinity
      var q: Int = 1
      while q < length do
        var s: Double = crossing(q, apex(k))
        while s <= border(k) do
          k -= 1
          s = crossing(q, apex(k))
        k += 1
        apex(k) = q
        border(k) = s
        border(k + 1) = Double.PositiveInfinity
        q += 1

      k = 0
      q = 0
      while q < length do
        while border(k + 1) < q do k += 1
        val d: Double = (q - apex(k)).toDouble
        squared(start + q * stride) = d * d + f(apex(k))
        source(start + q * stride) = from(apex(k))
        q += 1
    end run

    /** Where the parabola standing at `q` takes over from the one at `p`. */
    private def crossing(q: Int, p: Int): Double =
      ((f(q) + q.toDouble * q) - (f(p) + p.toDouble * p)) / (2.0 * (q - p))
    end crossing
  end EnvelopeLine

end DistanceField
