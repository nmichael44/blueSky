package bluesky.core.world

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.math.HashCodes.HashPrime
import bluesky.core.model.TileCoord
import java.util.Arrays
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
  private val dirIndices: IArray[Byte],
):
  import FlowField.*

  def isReachable(coord: TileCoord): Boolean =
    inBounds(coord) && distances(indexOf(coord)) < UnreachableCost
  end isReachable

  def distanceAt(coord: TileCoord): Int =
    if inBounds(coord) then distances(indexOf(coord)) else UnreachableCost
  end distanceAt

  def directionAt(coord: TileCoord): Vec2 =
    if inBounds(coord) then
      val dirIdx: Int = dirIndices(indexOf(coord)).toInt
      if dirIdx >= ZeroCoord then NeighborVec(dirIdx) else Vec2.Zero
    else Vec2.Zero
  end directionAt

  /** Returns the lowest-cost neighbor tile from `coord`, or `None` at the goal or unreachable tiles. */
  def nextTileFrom(coord: TileCoord): Option[TileCoord] =
    if inBounds(coord) then
      val dirIdx: Int = dirIndices(indexOf(coord)).toInt
      if dirIdx < ZeroCoord then None
      else Some(TileCoord(coord.x + NeighborDx(dirIdx), coord.y + NeighborDy(dirIdx)))
    else None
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
        dirIndices.sameElements(that.dirIndices)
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
  private inline val OrthogonalCost = 10
  private inline val DiagonalCost = 14
  private inline val GoalCost = 0
  private inline val UnreachableCost = Int.MaxValue
  private inline val MaxGoalSeedRing = 3
  private inline val InvSqrt2Raw = 46341L // round(65536 / sqrt(2))
  private inline val DirNorth = 0
  private inline val DirEast = 1
  private inline val DirSouth = 2
  private inline val DirWest = 3
  private inline val DirNorthEast = 4
  private inline val DirSouthEast = 5
  private inline val DirSouthWest = 6
  private inline val DirNorthWest = 7

  private val NoDirection: Byte = -1
  private val InvSqrt2: Fixed = Fixed.fromRaw(InvSqrt2Raw)
  private val NegInvSqrt2: Fixed = -InvSqrt2

  // Deterministic 8-neighbor order: N, E, S, W, NE, SE, SW, NW
  private val NeighborDx: IArray[Int] = IArray(0, 1, 0, -1, 1, 1, -1, -1)
  private val NeighborDy: IArray[Int] = IArray(-1, 0, 1, 0, -1, 1, 1, -1)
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

  /** Precomputes a flat passability mask for `map` + `dynamicBlocked` so multiple flow fields can share it. */
  def buildPassabilityMask(map: StaticMap, dynamicBlocked: BitSet): IArray[Boolean] =
    val totalTiles: Int = map.width * map.height
    val mask: Array[Boolean] = new Array[Boolean](totalTiles)
    val tiles: IArray[Tile] = map.tiles
    var i: Int = ZeroCoord
    while i < totalTiles do
      mask(i) = tiles(i).isWalkable
      i += StepOne
    dynamicBlocked.foreach: blockedIdx =>
      if blockedIdx >= ZeroCoord && blockedIdx < totalTiles then mask(blockedIdx) = false
    IArray.unsafeFromArray(mask)
  end buildPassabilityMask

  /** Computes a deterministic flow field toward `goal` avoiding static and dynamic blocked tiles. */
  def compute(
    map: StaticMap,
    dynamicBlocked: BitSet,
    goal: TileCoord,
  ): FlowField =
    computeWithMask(map, buildPassabilityMask(map, dynamicBlocked), goal)
  end compute

  /** Computes a deterministic flow field using a precomputed passability mask (zero `BitSet` lookups in BFS). */
  def computeWithMask(
    map: StaticMap,
    passable: IArray[Boolean],
    goal: TileCoord,
  ): FlowField =
    val width: Int = map.width
    val height: Int = map.height
    val totalTiles: Int = width * height
    val dist: Array[Int] = new Array[Int](totalTiles)
    val dirIdx: Array[Byte] = new Array[Byte](totalTiles)
    Arrays.fill(dist, UnreachableCost)
    Arrays.fill(dirIdx, NoDirection)

    if map.inBounds(goal) then
      val lastX: Int = width - StepOne
      val lastY: Int = height - StepOne
      val queueCap: Int = totalTiles + StepOne
      val queue: Array[Int] = new Array[Int](queueCap)
      val inQueue: Array[Boolean] = new Array[Boolean](totalTiles)
      var head: Int = ZeroCoord
      var tail: Int = ZeroCoord

      def enqueueSeed(tx: Int, ty: Int): Unit =
        if tx >= ZeroCoord && tx < width && ty >= ZeroCoord && ty < height then
          val idx: Int = ty * width + tx
          if passable(idx) && dist(idx) == UnreachableCost then
            dist(idx) = GoalCost
            queue(tail) = idx
            tail += StepOne
            if tail == queueCap then tail = ZeroCoord
            inQueue(idx) = true
      end enqueueSeed

      def relaxNeighbor(nIdx: Int, candidateDist: Int): Unit =
        if candidateDist < dist(nIdx) then
          dist(nIdx) = candidateDist
          if !inQueue(nIdx) then
            queue(tail) = nIdx
            tail += StepOne
            if tail == queueCap then tail = ZeroCoord
            inQueue(nIdx) = true
      end relaxNeighbor

      val goalIdx: Int = goal.y * width + goal.x
      if passable(goalIdx) then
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
        head += StepOne
        if head == queueCap then head = ZeroCoord
        inQueue(currentIdx) = false

        val cy: Int = currentIdx / width
        val cx: Int = currentIdx - cy * width
        val currentDist: Int = dist(currentIdx)
        val orthoDist: Int = currentDist + OrthogonalCost
        val diagDist: Int = currentDist + DiagonalCost

        val nIdxN: Int = currentIdx - width
        val nIdxE: Int = currentIdx + StepOne
        val nIdxS: Int = currentIdx + width
        val nIdxW: Int = currentIdx - StepOne

        val passN: Boolean = cy > ZeroCoord && passable(nIdxN)
        val passE: Boolean = cx < lastX && passable(nIdxE)
        val passS: Boolean = cy < lastY && passable(nIdxS)
        val passW: Boolean = cx > ZeroCoord && passable(nIdxW)

        // Deterministic relaxation order: N, E, S, W, NE, SE, SW, NW
        if passN then relaxNeighbor(nIdxN, orthoDist)
        if passE then relaxNeighbor(nIdxE, orthoDist)
        if passS then relaxNeighbor(nIdxS, orthoDist)
        if passW then relaxNeighbor(nIdxW, orthoDist)
        if passE && passN && passable(nIdxN + StepOne) then relaxNeighbor(nIdxN + StepOne, diagDist)
        if passE && passS && passable(nIdxS + StepOne) then relaxNeighbor(nIdxS + StepOne, diagDist)
        if passW && passS && passable(nIdxS - StepOne) then relaxNeighbor(nIdxS - StepOne, diagDist)
        if passW && passN && passable(nIdxN - StepOne) then relaxNeighbor(nIdxN - StepOne, diagDist)

      // Build compact direction indices pointing to lowest-cost reachable neighbor
      var y: Int = ZeroCoord
      while y < height do
        val rowBase: Int = y * width
        var x: Int = ZeroCoord
        while x < width do
          val idx: Int = rowBase + x
          val myDist: Int = dist(idx)
          if myDist > GoalCost && myDist < UnreachableCost then
            var bestDist: Int = myDist
            var bestDir: Int = NoDirection.toInt

            val nIdxN: Int = idx - width
            val nIdxE: Int = idx + StepOne
            val nIdxS: Int = idx + width
            val nIdxW: Int = idx - StepOne

            val passN: Boolean = y > ZeroCoord && passable(nIdxN)
            val passE: Boolean = x < lastX && passable(nIdxE)
            val passS: Boolean = y < lastY && passable(nIdxS)
            val passW: Boolean = x > ZeroCoord && passable(nIdxW)

            if passN then
              val d: Int = dist(nIdxN)
              if d < bestDist then
                bestDist = d
                bestDir = DirNorth
            if passE then
              val d: Int = dist(nIdxE)
              if d < bestDist then
                bestDist = d
                bestDir = DirEast
            if passS then
              val d: Int = dist(nIdxS)
              if d < bestDist then
                bestDist = d
                bestDir = DirSouth
            if passW then
              val d: Int = dist(nIdxW)
              if d < bestDist then
                bestDist = d
                bestDir = DirWest
            if passE && passN && passable(nIdxN + StepOne) then
              val d: Int = dist(nIdxN + StepOne)
              if d < bestDist then
                bestDist = d
                bestDir = DirNorthEast
            if passE && passS && passable(nIdxS + StepOne) then
              val d: Int = dist(nIdxS + StepOne)
              if d < bestDist then
                bestDist = d
                bestDir = DirSouthEast
            if passW && passS && passable(nIdxS - StepOne) then
              val d: Int = dist(nIdxS - StepOne)
              if d < bestDist then
                bestDist = d
                bestDir = DirSouthWest
            if passW && passN && passable(nIdxN - StepOne) then
              val d: Int = dist(nIdxN - StepOne)
              if d < bestDist then
                bestDist = d
                bestDir = DirNorthWest

            dirIdx(idx) = bestDir.toByte
          x += StepOne
        y += StepOne

    FlowField(
      width = width,
      height = height,
      goal = goal,
      distances = IArray.unsafeFromArray(dist),
      dirIndices = IArray.unsafeFromArray(dirIdx),
    )
  end computeWithMask

end FlowField
