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
  private val cutOffCost: Int,
):
  import FlowField.*

  def isReachable(coord: TileCoord): Boolean =
    inBounds(coord) && distances(indexOf(coord)) < UnreachableCost
  end isReachable

  def distanceAt(coord: TileCoord): Int =
    if inBounds(coord) then distances(indexOf(coord)) else UnreachableCost
  end distanceAt

  /** Length of the way from `coord` in tiles. It is 0 where the way ends: at the goal, or on the free tiles nearest to
    * a blocked one. Held tiles count like any others. Only for reachable tiles.
    */
  def tilesToGoal(coord: TileCoord): Fixed =
    require(isReachable(coord), s"No way from $coord to $goal")
    Fixed.fromRatio((distanceAt(coord) % HeldTileCost).toLong, OrthogonalCost.toLong)
  end tilesToGoal

  /** Whether held tiles separate `coord` from the goal. Those around a goal that is held itself do not count, as they
    * are in everybody's way.
    */
  def isCutOff(coord: TileCoord): Boolean =
    val distance: Int = distanceAt(coord)
    distance >= cutOffCost && distance != UnreachableCost
  end isCutOff

  /** Whether the goal is on a held tile. */
  def isGoalHeld: Boolean = cutOffCost > HeldTileCost

  /** Whether the next step from `coord` leads onto a held tile, or `coord` is the goal and is held itself. There is no
    * way around it then.
    */
  def isAtHeldTile(coord: TileCoord): Boolean =
    val distance: Int = distanceAt(coord)
    if distance == GoalCost then isGoalHeld
    else nextTileFrom(coord).exists(distance - distanceAt(_) >= HeldTileCost)
  end isAtHeldTile

  def directionAt(coord: TileCoord): Vec2 =
    if inBounds(coord) then NeighborVec(dirIndices(indexOf(coord))) else Vec2.Zero
  end directionAt

  /** Returns the next tile on a shortest way from `coord`, or `None` at the goal or unreachable tiles. */
  def nextTileFrom(coord: TileCoord): Option[TileCoord] =
    if inBounds(coord) then
      val dirIdx: Int = dirIndices(indexOf(coord)).toInt
      if dirIdx == NoDirection then None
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
        cutOffCost == that.cutOffCost &&
        distances.sameElements(that.distances) &&
        dirIndices.sameElements(that.dirIndices)
      case _ =>
        false
  end equals

  override def hashCode(): Int =
    var h: Int = width * HashPrime + height
    h = h * HashPrime + goal.hashCode()
    h = h * HashPrime + building.hashCode()
    h = h * HashPrime + cutOffCost
    var i: Int = 0
    while i < distances.length do
      h = h * HashPrime + distances(i)
      i += 1
    i = 0
    while i < dirIndices.length do
      h = h * HashPrime + dirIndices(i).toInt
      i += 1
    h
  end hashCode

end FlowField

object FlowField:
  private inline val OrthogonalCost = 10
  private inline val DiagonalCost = 14
  private inline val GoalCost = 0
  // Much more than the longest way on any map, so held tiles are only crossed when there is no way around them.
  private inline val HeldTileCost = 100000
  private inline val UnreachableCost = Int.MaxValue
  private inline val InvSqrt2Raw = 46341L // round(65536 / sqrt(2))

  // Positions in the neighbor tables below. None of them, `NoDirection` included, may contain `QueuedFlag`.
  private inline val NoDirection = 0
  private inline val DirNorth = 1
  private inline val DirEast = 2
  private inline val DirSouth = 3
  private inline val DirWest = 4
  private inline val DirNorthEast = 5
  private inline val DirSouthEast = 6
  private inline val DirSouthWest = 7
  private inline val DirNorthWest = 8
  private inline val QueuedFlag = 16 // Set in the direction of a tile while it is in the queue

  private val InvSqrt2: Fixed = Fixed.fromRaw(InvSqrt2Raw)
  private val NegInvSqrt2: Fixed = -InvSqrt2

  // No direction, then the 8 neighbors in deterministic order: N, E, S, W, NE, SE, SW, NW
  private val NeighborDx: IArray[Int] = IArray(0, 0, 1, 0, -1, 1, 1, -1, -1)
  private val NeighborDy: IArray[Int] = IArray(0, -1, 0, 1, 0, -1, 1, 1, -1)
  private val NeighborVec: IArray[Vec2] = IArray(
    Vec2.Zero,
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
    map.walkable.copyToArray(mask)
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
    computeWithMask(map, buildPassabilityMask(map, dynamicBlocked), BitSet.empty, goal, None)
  end compute

  /** Computes a deterministic flow field using a precomputed passability mask (zero `BitSet` lookups in BFS).
    *
    * `building` is the one that covers `goal`, if any. The flow field then leads to the nearest of its four sides.
    *
    * Units stand on the `held` tiles. The flow field leads around them, or across them where there is no other way.
    */
  def computeWithMask(
    map: StaticMap,
    passable: IArray[Boolean],
    held: BitSet,
    goal: TileCoord,
    building: Option[Footprint],
  ): FlowField =
    val width: Int = map.width
    val height: Int = map.height
    val totalTiles: Int = width * height
    require(passable.length == totalTiles, s"Mask has ${passable.length} tiles, but the map is ${width}x$height")
    val dist: Array[Int] = new Array[Int](totalTiles)
    val dirIdx: Array[Byte] = new Array[Byte](totalTiles)
    Arrays.fill(dist, UnreachableCost)
    // A new array is already full of zeros.
    if NoDirection != 0 then Arrays.fill(dirIdx, NoDirection.toByte)

    val free: IArray[Boolean] = if held.isEmpty then passable else withoutHeld(passable, held)
    if map.inBounds(goal) then
      val queue: Array[Int] = new Array[Int](totalTiles + 1)
      val seedCount: Int = enqueueSeeds(map, passable, goal, building, dist, queue)
      if held.isEmpty then spreadOut(width, height, passable, dist, dirIdx, queue, seedCount)
      else
        // Most tiles have a way around the held ones, so these are walls at first. Their neighbors then lead across
        // them, to the tiles that are still without a way.
        spreadBesideHeld(width, height, free, dist, dirIdx, queue, keepFree(queue, seedCount, free))
        val nearHeldCount: Int = enqueueNearHeld(width, height, passable, held, dist, dirIdx, queue)
        spreadAcrossHeld(width, height, passable, free, dist, dirIdx, queue, nearHeldCount)

    FlowField(
      width = width,
      height = height,
      goal = goal,
      building = building,
      distances = IArray.unsafeFromArray(dist),
      dirIndices = IArray.unsafeFromArray(dirIdx),
      cutOffCost = if held.isEmpty then HeldTileCost else cutOffCostOf(dist, free),
    )
  end computeWithMask

  private def withoutHeld(passable: IArray[Boolean], held: BitSet): IArray[Boolean] =
    val free: Array[Boolean] = new Array[Boolean](passable.length)
    passable.copyToArray(free)
    held.foreach(free(_) = false)
    IArray.unsafeFromArray(free)
  end withoutHeld

  /** Moves the free tiles among the first `count` ones to the start of `queue`, and returns their number. */
  private def keepFree(queue: Array[Int], count: Int, free: IArray[Boolean]): Int =
    var kept: Int = 0
    var i: Int = 0
    while i < count do
      if free(queue(i)) then
        queue(kept) = queue(i)
        kept += 1
      i += 1
    kept
  end keepFree

  /** Puts all tiles with a way that are held, or touch a held one, at the start of `queue`. Returns their number. */
  private def enqueueNearHeld(
    width: Int,
    height: Int,
    passable: IArray[Boolean],
    held: BitSet,
    dist: Array[Int],
    dirIdx: Array[Byte],
    queue: Array[Int],
  ): Int =
    var count: Int = 0
    held.foreach: heldIdx =>
      if passable(heldIdx) then
        val heldY: Int = heldIdx / width
        val heldX: Int = heldIdx - heldY * width
        var y: Int = math.max(heldY - 1, 0)
        while y <= math.min(heldY + 1, height - 1) do
          var x: Int = math.max(heldX - 1, 0)
          while x <= math.min(heldX + 1, width - 1) do
            val idx: Int = y * width + x
            if dist(idx) != UnreachableCost && (dirIdx(idx) & QueuedFlag) == 0 then
              dirIdx(idx) = (dirIdx(idx) | QueuedFlag).toByte
              queue(count) = idx
              count += 1
            x += 1
          y += 1
    count
  end enqueueNearHeld

  /** Extends the ways from the first `count` tiles in `queue` to all `passable` tiles that they lead to. */
  private def spreadOut(
    width: Int,
    height: Int,
    passable: IArray[Boolean],
    dist: Array[Int],
    dirIdx: Array[Byte],
    queue: Array[Int],
    count: Int,
  ): Unit =
    spread(crossesHeld = false, lastWins = false, width, height, passable, passable, dist, dirIdx, queue, count)
  end spreadOut

  /** Like `spreadOut`, but over the `free` tiles only, with held ones among them.
    *
    * Of several shortest ways, the last one found wins here. It keeps away from a line of holding units up to the end
    * of the line, while the first one leads along it, where these units push others aside at every step.
    */
  private def spreadBesideHeld(
    width: Int,
    height: Int,
    free: IArray[Boolean],
    dist: Array[Int],
    dirIdx: Array[Byte],
    queue: Array[Int],
    count: Int,
  ): Unit =
    spread(crossesHeld = false, lastWins = true, width, height, free, free, dist, dirIdx, queue, count)
  end spreadBesideHeld

  /** Like `spreadBesideHeld`, but over all `passable` tiles. Those that are not `free` are held. */
  private def spreadAcrossHeld(
    width: Int,
    height: Int,
    passable: IArray[Boolean],
    free: IArray[Boolean],
    dist: Array[Int],
    dirIdx: Array[Byte],
    queue: Array[Int],
    count: Int,
  ): Unit =
    spread(crossesHeld = true, lastWins = true, width, height, passable, free, dist, dirIdx, queue, count)
  end spreadAcrossHeld

  /** The search loop. It is inlined, so that it does not look for held tiles where there are none. */
  private inline def spread(
    inline crossesHeld: Boolean,
    inline lastWins: Boolean,
    width: Int,
    height: Int,
    passable: IArray[Boolean],
    free: IArray[Boolean],
    dist: Array[Int],
    dirIdx: Array[Byte],
    queue: Array[Int],
    count: Int,
  ): Unit =
    val lastX: Int = width - 1
    val lastY: Int = height - 1
    val queueCap: Int = queue.length

    // `dirBack` leads from the neighbor to the current tile. The last one written belongs to the shortest way.
    // Returns the new `tail`: if it changed a `var` outside, the compiler would move that into an `IntRef` object.
    def relaxNeighbor(nIdx: Int, candidateDist: Int, dirBack: Int, tail: Int): Int =
      if candidateDist < dist(nIdx) then
        dist(nIdx) = candidateDist
        val isQueued: Boolean = (dirIdx(nIdx) & QueuedFlag) != 0
        dirIdx(nIdx) = (dirBack | QueuedFlag).toByte
        if isQueued then tail
        else
          queue(tail) = nIdx
          val newTail: Int = tail + 1
          if newTail == queueCap then 0 else newTail
      else
        if lastWins && candidateDist == dist(nIdx) then
          dirIdx(nIdx) = (dirBack | (dirIdx(nIdx) & QueuedFlag)).toByte
        tail
    end relaxNeighbor

    // Two units that stand diagonally to each other leave no room to pass between them.
    def diagonalCost(sideA: Int, sideB: Int): Int =
      if crossesHeld && !(free(sideA) && free(sideB)) then DiagonalCost + HeldTileCost else DiagonalCost
    end diagonalCost

    var head: Int = 0
    var tail: Int = count
    while head != tail do
      val currentIdx: Int = queue(head)
      head += 1
      if head == queueCap then head = 0
      dirIdx(currentIdx) = (dirIdx(currentIdx) & ~QueuedFlag).toByte

      val cy: Int = currentIdx / width
      val cx: Int = currentIdx - cy * width
      // This is the cost of getting here from a neighbor.
      val currentDist: Int =
        if crossesHeld && !free(currentIdx) then dist(currentIdx) + HeldTileCost else dist(currentIdx)
      val orthoDist: Int = currentDist + OrthogonalCost

      val nIdxN: Int = currentIdx - width
      val nIdxE: Int = currentIdx + 1
      val nIdxS: Int = currentIdx + width
      val nIdxW: Int = currentIdx - 1

      val passN: Boolean = cy > 0 && passable(nIdxN)
      val passE: Boolean = cx < lastX && passable(nIdxE)
      val passS: Boolean = cy < lastY && passable(nIdxS)
      val passW: Boolean = cx > 0 && passable(nIdxW)

      // Deterministic relaxation order: N, E, S, W, NE, SE, SW, NW
      if passN then tail = relaxNeighbor(nIdxN, orthoDist, DirSouth, tail)
      if passE then tail = relaxNeighbor(nIdxE, orthoDist, DirWest, tail)
      if passS then tail = relaxNeighbor(nIdxS, orthoDist, DirNorth, tail)
      if passW then tail = relaxNeighbor(nIdxW, orthoDist, DirEast, tail)
      if passE && passN && passable(nIdxN + 1) then
        tail = relaxNeighbor(nIdxN + 1, currentDist + diagonalCost(nIdxN, nIdxE), DirSouthWest, tail)
      if passE && passS && passable(nIdxS + 1) then
        tail = relaxNeighbor(nIdxS + 1, currentDist + diagonalCost(nIdxS, nIdxE), DirNorthWest, tail)
      if passW && passS && passable(nIdxS - 1) then
        tail = relaxNeighbor(nIdxS - 1, currentDist + diagonalCost(nIdxS, nIdxW), DirNorthEast, tail)
      if passW && passN && passable(nIdxN - 1) then
        tail = relaxNeighbor(nIdxN - 1, currentDist + diagonalCost(nIdxN, nIdxW), DirSouthEast, tail)
  end spread

  /** The distance from which on a tile is cut off. If the goal is held, all ways to it cross a held tile or more. Only
    * the free tiles from where a way crosses more of them than from others are cut off.
    */
  private def cutOffCostOf(dist: Array[Int], free: IArray[Boolean]): Int =
    var nearest: Int = UnreachableCost
    var i: Int = 0
    while i < dist.length && nearest != GoalCost do
      if dist(i) < nearest && free(i) then nearest = dist(i)
      i += 1
    if nearest == UnreachableCost then UnreachableCost else (nearest / HeldTileCost + 1) * HeldTileCost
  end cutOffCostOf

  /** Puts the tiles where the way ends at the start of `queue`, with distance 0 in `dist`, and returns their number. */
  private def enqueueSeeds(
    map: StaticMap,
    passable: IArray[Boolean],
    goal: TileCoord,
    building: Option[Footprint],
    dist: Array[Int],
    queue: Array[Int],
  ): Int =
    var count: Int = 0

    def enqueueSeed(tx: Int, ty: Int): Unit =
      if map.inBounds(tx, ty) then
        val idx: Int = map.indexOf(tx, ty)
        if passable(idx) && dist(idx) == UnreachableCost then
          dist(idx) = GoalCost
          queue(count) = idx
          count += 1
    end enqueueSeed

    // Leaves out the tiles that only touch a corner: a worker in the middle of one is too far away to deliver.
    def enqueueSides(footprint: Footprint): Unit =
      val left: Int = footprint.anchor.x
      val top: Int = footprint.anchor.y
      val size: Int = footprint.size
      val northY: Int = top - 1
      val eastX: Int = left + size
      val southY: Int = top + size
      val westX: Int = left - 1
      var i: Int = 0
      while i < size do
        val x: Int = left + i
        val y: Int = top + i
        enqueueSeed(x, northY)
        enqueueSeed(eastX, y)
        enqueueSeed(x, southY)
        enqueueSeed(westX, y)
        i += 1
    end enqueueSides

    if passable(map.indexOf(goal.x, goal.y)) then
      enqueueSeed(goal.x, goal.y)
    else
      building.foreach(enqueueSides)
      // Not a building (e.g. a cliff or wide water body), or one with no free side: find the nearest passable ring.
      val maxRing: Int =
        math.max(math.max(goal.x, map.width - 1 - goal.x), math.max(goal.y, map.height - 1 - goal.y))
      var ring: Int = 1
      while count == 0 && ring <= maxRing do
        val dyMin: Int = math.max(-ring, -goal.y)
        val dyMax: Int = math.min(ring, map.height - 1 - goal.y)
        val dxMin: Int = math.max(-ring, -goal.x)
        val dxMax: Int = math.min(ring, map.width - 1 - goal.x)
        var dy: Int = dyMin
        while dy <= dyMax do
          val y: Int = goal.y + dy
          val isWholeRow: Boolean = math.abs(dy) == ring
          var dx: Int = dxMin
          while dx <= dxMax do
            if isWholeRow || math.abs(dx) == ring then enqueueSeed(goal.x + dx, y)
            dx += 1
          dy += 1
        ring += 1
    count
  end enqueueSeeds
end FlowField
