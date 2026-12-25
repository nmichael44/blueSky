package bluesky.core.world

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.math.HashCodes.HashPrime
import bluesky.core.model.TileCoord
import java.util.Arrays
import scala.collection.immutable.BitSet

/** Immutable 2D vector flow field pointing every walkable tile downhill toward `goal`, or toward the nearest side of
  * `building` when the goal is inside one.
  *
  * Built purely via referentially transparent local mutation (local `Array`s frozen to `IArray`).
  * Safe to compute concurrently across CPU cores via Cats Effect `Parallel` (`parTraverse`).
  */
final class FlowField private (
  val width: Int,
  val height: Int,
  val goal: TileCoord,
  val building: Option[Footprint],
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
      if dirIdx >= 0 then NeighborVec(dirIdx) else Vec2.Zero
    else Vec2.Zero
  end directionAt

  /** Returns the lowest-cost neighbor tile from `coord`, or `None` at the goal or unreachable tiles. */
  def nextTileFrom(coord: TileCoord): Option[TileCoord] =
    if inBounds(coord) then
      val dirIdx: Int = dirIndices(indexOf(coord)).toInt
      if dirIdx < 0 then None
      else Some(TileCoord(coord.x + NeighborDx(dirIdx), coord.y + NeighborDy(dirIdx)))
    else None
  end nextTileFrom

  private def inBounds(coord: TileCoord): Boolean =
    coord.x >= 0 && coord.x < width && coord.y >= 0 && coord.y < height
  end inBounds

  private def indexOf(coord: TileCoord): Int = coord.y * width + coord.x

  override def equals(other: Any): Boolean =
    other match
      case that: FlowField =>
        width == that.width &&
        height == that.height &&
        goal == that.goal &&
        building == that.building &&
        distances.sameElements(that.distances) &&
        dirIndices.sameElements(that.dirIndices)
      case _ =>
        false
  end equals

  override def hashCode(): Int =
    var h: Int = ((width * HashPrime + height) * HashPrime) + goal.hashCode()
    var i: Int = 0
    while i < distances.length do
      h = h * HashPrime + distances(i)
      i += 1
    h
  end hashCode

end FlowField

object FlowField:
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
    var i: Int = 0
    while i < totalTiles do
      mask(i) = tiles(i).isWalkable
      i += 1
    dynamicBlocked.foreach: blockedIdx =>
      if blockedIdx >= 0 && blockedIdx < totalTiles then mask(blockedIdx) = false
    IArray.unsafeFromArray(mask)
  end buildPassabilityMask

  /** Computes a deterministic flow field toward `goal` avoiding static and dynamic blocked tiles. A blocked goal is
    * approached from the free tiles nearest to it, whatever blocks it.
    */
  def compute(
    map: StaticMap,
    dynamicBlocked: BitSet,
    goal: TileCoord,
  ): FlowField =
    computeWithMask(map, buildPassabilityMask(map, dynamicBlocked), goal, None)
  end compute

  /** Computes a deterministic flow field using a precomputed passability mask (zero `BitSet` lookups in BFS).
    *
    * `building` is the one that covers `goal`, if any. The flow field then leads to the nearest of its four sides.
    */
  def computeWithMask(
    map: StaticMap,
    passable: IArray[Boolean],
    goal: TileCoord,
    building: Option[Footprint],
  ): FlowField =
    val width: Int = map.width
    val height: Int = map.height
    val totalTiles: Int = width * height
    val dist: Array[Int] = new Array[Int](totalTiles)
    val dirIdx: Array[Byte] = new Array[Byte](totalTiles)
    Arrays.fill(dist, UnreachableCost)
    Arrays.fill(dirIdx, NoDirection)

    if map.inBounds(goal) then
      val lastX: Int = width - 1
      val lastY: Int = height - 1
      val queueCap: Int = totalTiles + 1
      val queue: Array[Int] = new Array[Int](queueCap)
      val inQueue: Array[Boolean] = new Array[Boolean](totalTiles)
      var head: Int = 0
      var tail: Int = 0

      def enqueueSeed(tx: Int, ty: Int): Unit =
        if tx >= 0 && tx < width && ty >= 0 && ty < height then
          val idx: Int = ty * width + tx
          if passable(idx) && dist(idx) == UnreachableCost then
            dist(idx) = GoalCost
            queue(tail) = idx
            tail += 1
            if tail == queueCap then tail = 0
            inQueue(idx) = true
      end enqueueSeed

      // Leaves out the tiles that only touch a corner: a worker in the middle of one is too far away to deliver.
      def enqueueSides(footprint: Footprint): Unit =
        val left: Int = footprint.anchor.x
        val top: Int = footprint.anchor.y
        var i: Int = 0
        while i < footprint.size do
          enqueueSeed(left + i, top - 1)
          enqueueSeed(left + footprint.size, top + i)
          enqueueSeed(left + i, top + footprint.size)
          enqueueSeed(left - 1, top + i)
          i += 1
      end enqueueSides

      def relaxNeighbor(nIdx: Int, candidateDist: Int): Unit =
        if candidateDist < dist(nIdx) then
          dist(nIdx) = candidateDist
          if !inQueue(nIdx) then
            queue(tail) = nIdx
            tail += 1
            if tail == queueCap then tail = 0
            inQueue(nIdx) = true
      end relaxNeighbor

      val goalIdx: Int = goal.y * width + goal.x
      if passable(goalIdx) then
        enqueueSeed(goal.x, goal.y)
      else
        building.foreach(enqueueSides)
        // Not a building (e.g. a cliff), or one without a free side: seed from the nearest passable ring around `goal`.
        var ring: Int = 1
        while head == tail && ring <= MaxGoalSeedRing do
          var dy: Int = -ring
          while dy <= ring do
            var dx: Int = -ring
            while dx <= ring do
              if math.abs(dx) == ring || math.abs(dy) == ring then
                enqueueSeed(goal.x + dx, goal.y + dy)
              dx += 1
            dy += 1
          ring += 1

      while head != tail do
        val currentIdx: Int = queue(head)
        head += 1
        if head == queueCap then head = 0
        inQueue(currentIdx) = false

        val cy: Int = currentIdx / width
        val cx: Int = currentIdx - cy * width
        val currentDist: Int = dist(currentIdx)
        val orthoDist: Int = currentDist + OrthogonalCost
        val diagDist: Int = currentDist + DiagonalCost

        val nIdxN: Int = currentIdx - width
        val nIdxE: Int = currentIdx + 1
        val nIdxS: Int = currentIdx + width
        val nIdxW: Int = currentIdx - 1

        val passN: Boolean = cy > 0 && passable(nIdxN)
        val passE: Boolean = cx < lastX && passable(nIdxE)
        val passS: Boolean = cy < lastY && passable(nIdxS)
        val passW: Boolean = cx > 0 && passable(nIdxW)

        // Deterministic relaxation order: N, E, S, W, NE, SE, SW, NW
        if passN then relaxNeighbor(nIdxN, orthoDist)
        if passE then relaxNeighbor(nIdxE, orthoDist)
        if passS then relaxNeighbor(nIdxS, orthoDist)
        if passW then relaxNeighbor(nIdxW, orthoDist)
        if passE && passN && passable(nIdxN + 1) then relaxNeighbor(nIdxN + 1, diagDist)
        if passE && passS && passable(nIdxS + 1) then relaxNeighbor(nIdxS + 1, diagDist)
        if passW && passS && passable(nIdxS - 1) then relaxNeighbor(nIdxS - 1, diagDist)
        if passW && passN && passable(nIdxN - 1) then relaxNeighbor(nIdxN - 1, diagDist)

      // Build compact direction indices pointing to lowest-cost reachable neighbor
      var y: Int = 0
      while y < height do
        val rowBase: Int = y * width
        var x: Int = 0
        while x < width do
          val idx: Int = rowBase + x
          val myDist: Int = dist(idx)
          if myDist > GoalCost && myDist < UnreachableCost then
            var bestDist: Int = myDist
            var bestDir: Int = NoDirection.toInt

            val nIdxN: Int = idx - width
            val nIdxE: Int = idx + 1
            val nIdxS: Int = idx + width
            val nIdxW: Int = idx - 1

            val passN: Boolean = y > 0 && passable(nIdxN)
            val passE: Boolean = x < lastX && passable(nIdxE)
            val passS: Boolean = y < lastY && passable(nIdxS)
            val passW: Boolean = x > 0 && passable(nIdxW)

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
            if passE && passN && passable(nIdxN + 1) then
              val d: Int = dist(nIdxN + 1)
              if d < bestDist then
                bestDist = d
                bestDir = DirNorthEast
            if passE && passS && passable(nIdxS + 1) then
              val d: Int = dist(nIdxS + 1)
              if d < bestDist then
                bestDist = d
                bestDir = DirSouthEast
            if passW && passS && passable(nIdxS - 1) then
              val d: Int = dist(nIdxS - 1)
              if d < bestDist then
                bestDist = d
                bestDir = DirSouthWest
            if passW && passN && passable(nIdxN - 1) then
              val d: Int = dist(nIdxN - 1)
              if d < bestDist then
                bestDist = d
                bestDir = DirNorthWest

            dirIdx(idx) = bestDir.toByte
          x += 1
        y += 1

    FlowField(
      width = width,
      height = height,
      goal = goal,
      building = building,
      distances = IArray.unsafeFromArray(dist),
      dirIndices = IArray.unsafeFromArray(dirIdx),
    )
  end computeWithMask

end FlowField
