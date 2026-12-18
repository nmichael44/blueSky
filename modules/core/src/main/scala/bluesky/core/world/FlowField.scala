package bluesky.core.world

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.TileCoord
import scala.collection.immutable.BitSet

/** Immutable 2D vector flow field pointing every walkable tile downhill toward `goal`.
  *
  * Built purely via referentially transparent local mutation (local `Array`s frozen to `IArray`).
  * Safe to compute concurrently across CPU cores via Cats Effect `Parallel` (`parTraverse`).
  */
final class FlowField private (
  val width: Int,
  val height: Int,
  val goal: TileCoord,
  private val distances: IArray[Int],
  private val directions: IArray[Vec2],
):
  import FlowField.*

  def isReachable(coord: TileCoord): Boolean =
    inBounds(coord) && distances(indexOf(coord)) < UnreachableCost
  end isReachable

  def distanceAt(coord: TileCoord): Int =
    if inBounds(coord) then distances(indexOf(coord)) else UnreachableCost
  end distanceAt

  def directionAt(coord: TileCoord): Vec2 =
    if inBounds(coord) then directions(indexOf(coord)) else Vec2.Zero
  end directionAt

  /** Returns the lowest-cost neighbor tile from `coord`, or `None` at the goal or unreachable tiles. */
  def nextTileFrom(coord: TileCoord): Option[TileCoord] =
    val dir: Vec2 = directionAt(coord)
    if dir.isZero then None
    else
      val dx: Int = if dir.x.isPositive then StepOne else if dir.x.isNegative then -StepOne else ZeroCoord
      val dy: Int = if dir.y.isPositive then StepOne else if dir.y.isNegative then -StepOne else ZeroCoord
      Some(TileCoord(coord.x + dx, coord.y + dy))
  end nextTileFrom

  private def inBounds(coord: TileCoord): Boolean =
    coord.x >= ZeroCoord && coord.x < width && coord.y >= ZeroCoord && coord.y < height
  end inBounds

  private def indexOf(coord: TileCoord): Int = coord.y * width + coord.x

  override def equals(other: Any): Boolean =
    other match
      case that: FlowField =>
        width == that.width &&
        height == that.height &&
        goal == that.goal &&
        distances.sameElements(that.distances) &&
        directions.sameElements(that.directions)
      case _ =>
        false
  end equals

  override def hashCode(): Int =
    var h: Int = ((width * HashPrime + height) * HashPrime) + goal.hashCode()
    var i: Int = ZeroCoord
    while i < distances.length do
      h = h * HashPrime + distances(i)
      i += StepOne
    h
  end hashCode

end FlowField

object FlowField:
  private inline val ZeroCoord = 0
  private inline val StepOne = 1
  private inline val HashPrime = 31
  private inline val OrthogonalCost = 10
  private inline val DiagonalCost = 14
  private inline val GoalCost = 0
  private inline val UnreachableCost = Int.MaxValue
  private inline val NeighborCount = 8
  private inline val CardinalCount = 4
  private inline val MaxGoalSeedRing = 3
  private inline val InvSqrt2Raw = 46341L // round(65536 / sqrt(2))

  private val InvSqrt2: Fixed = Fixed.fromRaw(InvSqrt2Raw)
  private val NegInvSqrt2: Fixed = -InvSqrt2

  // Deterministic 8-neighbor order: N, E, S, W, NE, SE, SW, NW
  private val NeighborDx: IArray[Int] = IArray(0, 1, 0, -1, 1, 1, -1, -1)
  private val NeighborDy: IArray[Int] = IArray(-1, 0, 1, 0, -1, 1, 1, -1)
  private val NeighborCost: IArray[Int] = IArray(
    OrthogonalCost,
    OrthogonalCost,
    OrthogonalCost,
    OrthogonalCost,
    DiagonalCost,
    DiagonalCost,
    DiagonalCost,
    DiagonalCost,
  )
  private val NeighborVec: IArray[Vec2] = IArray(
    Vec2(Fixed.Zero, Fixed.NegOne),
    Vec2(Fixed.One, Fixed.Zero),
    Vec2(Fixed.Zero, Fixed.One),
    Vec2(Fixed.NegOne, Fixed.Zero),
    Vec2(InvSqrt2, NegInvSqrt2),
    Vec2(InvSqrt2, InvSqrt2),
    Vec2(NegInvSqrt2, InvSqrt2),
    Vec2(NegInvSqrt2, NegInvSqrt2),
  )


  /** Computes a deterministic flow field toward `goal` avoiding static and dynamic blocked tiles. */
  def compute(
    map: StaticMap,
    dynamicBlocked: BitSet,
    goal: TileCoord,
  ): FlowField =
    val width: Int = map.width
    val height: Int = map.height
    val totalTiles: Int = width * height
    val dist: Array[Int] = Array.fill(totalTiles)(UnreachableCost)
    val dirs: Array[Vec2] = Array.fill(totalTiles)(Vec2.Zero)

    if map.inBounds(goal) then
      val queue: Array[Int] = new Array[Int](totalTiles)
      val inQueue: Array[Boolean] = new Array[Boolean](totalTiles)
      var head: Int = ZeroCoord
      var tail: Int = ZeroCoord

      def enqueueSeed(tx: Int, ty: Int): Unit =
        if isPassable(map, dynamicBlocked, tx, ty) then
          val idx: Int = map.indexOf(tx, ty)
          if dist(idx) == UnreachableCost then
            dist(idx) = GoalCost
            queue(tail) = idx
            tail = (tail + StepOne) % totalTiles
            inQueue(idx) = true
      end enqueueSeed

      if isPassable(map, dynamicBlocked, goal.x, goal.y) then
        enqueueSeed(goal.x, goal.y)
      else
        // Goal tile is occupied (e.g. a building); seed from the nearest passable ring around it.
        var ring: Int = StepOne
        while head == tail && ring <= MaxGoalSeedRing do
          var dy: Int = -ring
          while dy <= ring do
            var dx: Int = -ring
            while dx <= ring do
              if math.abs(dx) == ring || math.abs(dy) == ring then
                enqueueSeed(goal.x + dx, goal.y + dy)
              dx += StepOne
            dy += StepOne
          ring += StepOne

      while head != tail do
        val currentIdx: Int = queue(head)
        head = (head + StepOne) % totalTiles
        inQueue(currentIdx) = false

        val cx: Int = currentIdx % width
        val cy: Int = currentIdx / width
        val currentDist: Int = dist(currentIdx)

        var n: Int = ZeroCoord
        while n < NeighborCount do
          val dx: Int = NeighborDx(n)
          val dy: Int = NeighborDy(n)
          val nx: Int = cx + dx
          val ny: Int = cy + dy

          val canStep: Boolean =
            isPassable(map, dynamicBlocked, nx, ny) &&
              (n < CardinalCount ||
                (isPassable(map, dynamicBlocked, cx + dx, cy) && isPassable(map, dynamicBlocked, cx, cy + dy)))
          if canStep then
            val nIdx: Int = map.indexOf(nx, ny)
            val candidateDist: Int = currentDist + NeighborCost(n)
            if candidateDist < dist(nIdx) then
              dist(nIdx) = candidateDist
              if !inQueue(nIdx) then
                queue(tail) = nIdx
                tail = (tail + StepOne) % totalTiles
                inQueue(nIdx) = true
          n += StepOne

      // Build unit direction vectors pointing to lowest-cost reachable neighbor
      var y: Int = ZeroCoord
      while y < height do
        var x: Int = ZeroCoord
        while x < width do
          val idx: Int = map.indexOf(x, y)
          val myDist: Int = dist(idx)
          if myDist > GoalCost && myDist < UnreachableCost then
            var bestDist: Int = myDist
            var bestDir: Vec2 = Vec2.Zero
            var n: Int = ZeroCoord
            while n < NeighborCount do
              val dx: Int = NeighborDx(n)
              val dy: Int = NeighborDy(n)
              val nx: Int = x + dx
              val ny: Int = y + dy
              val canStep: Boolean =
                isPassable(map, dynamicBlocked, nx, ny) &&
                  (n < CardinalCount ||
                    (isPassable(map, dynamicBlocked, x + dx, y) && isPassable(map, dynamicBlocked, x, y + dy)))
              if canStep then
                val nDist: Int = dist(map.indexOf(nx, ny))
                if nDist < bestDist then
                  bestDist = nDist
                  bestDir = NeighborVec(n)
              n += StepOne
            dirs(idx) = bestDir
          x += StepOne
        y += StepOne

    FlowField(
      width = width,
      height = height,
      goal = goal,
      distances = IArray.unsafeFromArray(dist),
      directions = IArray.unsafeFromArray(dirs),
    )
  end compute

  private def isPassable(map: StaticMap, dynamicBlocked: BitSet, x: Int, y: Int): Boolean =
    map.isWalkable(x, y) && !dynamicBlocked.contains(map.indexOf(x, y))
  end isPassable

end FlowField
