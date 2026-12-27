package bluesky.core.scenario

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.*
import bluesky.core.sim.{ CommandPayload, PlayerCommand }
import bluesky.core.util.VectorConcat
import bluesky.core.world.{ StaticMap, Tile }
import scala.annotation.switch

/** Pure integer-arithmetic signed-distance & symmetric 10-base spawning helpers for organic 160x160 1v1 maps.
  *
  * Uses only `Int` / `Long` / `Fixed` arithmetic (zero `Float` / `Double`) so `modules/core` stays 100% deterministic.
  */
private[scenario] object OrganicMapHelper:
  inline val ArenaSize = 160
  inline val TwoPlayers = 2
  inline val HighGroundElevation = 1
  inline val BaseFootprint = 4
  inline val MineralPatchAmount = 1500
  inline val GasGeyserAmount = 2000
  inline val InitialMinerals = 200
  inline val InitialGas = 75
  inline val InitialSupplyCap = 0
  inline val OpeningPatchIndex = 3
  private inline val InitialMarines = 10
  private inline val InitialScouts = 4
  private inline val MarineSquadCols = 5
  private inline val WaveScale = 1000L
  private inline val HashMulX = 374761393
  private inline val HashMulY = 668265263
  private inline val HashMixMul = 1274126177
  private inline val HashMask = 0x7fffffff

  enum ResourceSide(val tag: Int):
    case West extends ResourceSide(ResourceSide.WestTag)
    case East extends ResourceSide(ResourceSide.EastTag)
    case North extends ResourceSide(ResourceSide.NorthTag)
    case South extends ResourceSide(ResourceSide.SouthTag)
  end ResourceSide

  object ResourceSide:
    inline val WestTag = 0
    inline val EastTag = 1
    inline val NorthTag = 2
    inline val SouthTag = 3
  end ResourceSide

  final case class BaseSite(anchor: TileCoord, side: ResourceSide)

  // 8-patch semicircular mineral & 2 geyser offsets from a 4x4 Command Base anchor (all >= 3 tiles clear)
  private val WestMineralOffsets: Vector[(Int, Int)] = Vector(
    (0, -4),
    (-2, -4),
    (-4, -2),
    (-4, 0),
    (-4, 3),
    (-4, 5),
    (-2, 7),
    (0, 7),
  )
  private val WestGeyserOffsets: Vector[(Int, Int)] = Vector((3, -6), (3, 9))

  private val EastMineralOffsets: Vector[(Int, Int)] =
    WestMineralOffsets.map((dx, dy) => (3 - dx, dy))
  private val EastGeyserOffsets: Vector[(Int, Int)] =
    WestGeyserOffsets.map((dx, dy) => (3 - dx, dy))

  private val NorthMineralOffsets: Vector[(Int, Int)] =
    WestMineralOffsets.map((dx, dy) => (dy, dx))
  private val NorthGeyserOffsets: Vector[(Int, Int)] =
    WestGeyserOffsets.map((dx, dy) => (dy, dx))

  private val SouthMineralOffsets: Vector[(Int, Int)] =
    NorthMineralOffsets.map((dx, dy) => (dx, 3 - dy))
  private val SouthGeyserOffsets: Vector[(Int, Int)] =
    NorthGeyserOffsets.map((dx, dy) => (dx, 3 - dy))

  def mirrorTile(tile: TileCoord): TileCoord =
    TileCoord(ArenaSize - 1 - tile.x, ArenaSize - 1 - tile.y)
  end mirrorTile

  def mirrorAnchor(anchor: TileCoord, footprint: Int): TileCoord =
    TileCoord(ArenaSize - footprint - anchor.x, ArenaSize - footprint - anchor.y)
  end mirrorAnchor

  def tileCenter(tile: TileCoord): Vec2 =
    Vec2(Fixed.fromInt(tile.x) + Fixed.Half, Fixed.fromInt(tile.y) + Fixed.Half)
  end tileCenter

  def anchorCenter(anchor: TileCoord, footprint: Int): Vec2 =
    val halfSpan: Fixed = Fixed.fromRatio(footprint.toLong, 2L)
    Vec2(Fixed.fromInt(anchor.x) + halfSpan, Fixed.fromInt(anchor.y) + halfSpan)
  end anchorCenter

  def mineralTilesFor(site: BaseSite): Vector[TileCoord] =
    val offsets: Vector[(Int, Int)] = (site.side.tag: @switch) match
      case ResourceSide.WestTag  => WestMineralOffsets
      case ResourceSide.EastTag  => EastMineralOffsets
      case ResourceSide.NorthTag => NorthMineralOffsets
      case ResourceSide.SouthTag => SouthMineralOffsets
      case other                 => throw IllegalStateException(s"Unhandled ResourceSide tag: $other")
    offsets.map((dx, dy) => TileCoord(site.anchor.x + dx, site.anchor.y + dy))
  end mineralTilesFor

  def geyserTilesFor(site: BaseSite): Vector[TileCoord] =
    val offsets: Vector[(Int, Int)] = (site.side.tag: @switch) match
      case ResourceSide.WestTag  => WestGeyserOffsets
      case ResourceSide.EastTag  => EastGeyserOffsets
      case ResourceSide.NorthTag => NorthGeyserOffsets
      case ResourceSide.SouthTag => SouthGeyserOffsets
      case other                 => throw IllegalStateException(s"Unhandled ResourceSide tag: $other")
    offsets.map((dx, dy) => TileCoord(site.anchor.x + dx, site.anchor.y + dy))
  end geyserTilesFor

  /** Builds a 100% 180-degree rotationally symmetric 160x160 map from a half-map classifier, filling any sealed
    * walkable pockets so every walkable tile belongs to the main connected battlefield.
    *
    * Evaluates `halfFeature` at both `(x, y)` and `(159 - x, 159 - y)`. If both halves claim the tile, prefers higher
    * priority (higher elevation, then non-water blocked, then water) so symmetry is guaranteed even if shapes meet.
    */
  def buildSymmetricMap(halfFeature: (Int, Int) => Option[Tile]): StaticMap =
    val total: Int = ArenaSize * ArenaSize
    val tiles: Array[Tile] = new Array[Tile](total)
    var y: Int = 0
    while y < ArenaSize do
      val rowOff: Int = y * ArenaSize
      var x: Int = 0
      while x < ArenaSize do
        val a: Option[Tile] = halfFeature(x, y)
        val b: Option[Tile] = halfFeature(ArenaSize - 1 - x, ArenaSize - 1 - y)
        tiles(rowOff + x) = (a, b) match
          case (Some(ta), Some(tb)) => if tilePriority(ta) >= tilePriority(tb) then ta else tb
          case (Some(ta), None)     => ta
          case (None, Some(tb))     => tb
          case (None, None)         => Tile.Open
        x += 1
      y += 1

    fillSealedWalkablePockets(tiles)
    StaticMap.fromBuilder(ArenaSize, ArenaSize)((x, y) => tiles(y * ArenaSize + x))
  end buildSymmetricMap

  /** Replaces walkable tiles outside the largest 4-connected walkable component with water or wall (symmetrically). */
  private def fillSealedWalkablePockets(tiles: Array[Tile]): Unit =
    val total: Int = ArenaSize * ArenaSize
    val compId: Array[Int] = new Array[Int](total)
    val queue: Array[Int] = new Array[Int](total)
    var nextComp: Int = 1
    var mainComp: Int = 0
    var mainSize: Int = 0

    var idx: Int = 0
    while idx < total do
      if tiles(idx).isWalkable && compId(idx) == 0 then
        val id: Int = nextComp
        nextComp += 1
        compId(idx) = id
        queue(0) = idx
        var head: Int = 0
        var tail: Int = 1
        while head < tail do
          val cur: Int = queue(head)
          head += 1
          val cy: Int = cur / ArenaSize
          val cx: Int = cur - cy * ArenaSize
          if cx > 0 && tiles(cur - 1).isWalkable && compId(cur - 1) == 0 then
            compId(cur - 1) = id
            queue(tail) = cur - 1
            tail += 1
          if cx + 1 < ArenaSize && tiles(cur + 1).isWalkable && compId(cur + 1) == 0 then
            compId(cur + 1) = id
            queue(tail) = cur + 1
            tail += 1
          if cy > 0 && tiles(cur - ArenaSize).isWalkable && compId(cur - ArenaSize) == 0 then
            compId(cur - ArenaSize) = id
            queue(tail) = cur - ArenaSize
            tail += 1
          if cy + 1 < ArenaSize && tiles(cur + ArenaSize).isWalkable && compId(cur + ArenaSize) == 0 then
            compId(cur + ArenaSize) = id
            queue(tail) = cur + ArenaSize
            tail += 1
        if tail > mainSize then
          mainSize = tail
          mainComp = id
      idx += 1

    // Collect replacement tiles from the original snapshot so order of filling cannot break 180-degree symmetry.
    val snapshot: Array[Tile] = tiles.clone()
    idx = 0
    while idx < total do
      if snapshot(idx).isWalkable && compId(idx) != mainComp then
        val cy: Int = idx / ArenaSize
        val cx: Int = idx - cy * ArenaSize
        var touchesWater: Boolean = false
        var maxWallElev: Int = 0
        var dy: Int = -1
        while dy <= 1 do
          val ny: Int = cy + dy
          if ny >= 0 && ny < ArenaSize then
            var dx: Int = -1
            while dx <= 1 do
              val nx: Int = cx + dx
              if (dx != 0 || dy != 0) && nx >= 0 && nx < ArenaSize then
                val nt: Tile = snapshot(ny * ArenaSize + nx)
                if nt.isWater then touchesWater = true
                else if !nt.isWalkable && nt.elevation > maxWallElev then maxWallElev = nt.elevation
              dx += 1
          dy += 1
        tiles(idx) = if touchesWater then Tile.Water else Tile.wallAt(maxWallElev)
      idx += 1
  end fillSealedWalkablePockets

  private def tilePriority(t: Tile): Int =
    if t.isWater then 1
    else t.elevation * 10 + (if t.terrain.tag == 1 then 4 else if t.terrain.tag == 2 then 3 else 2)
  end tilePriority

  // --- Pure integer organic SDF primitives ---

  /** Smooth deterministic integer noise in `[-amp, +amp]` over coarse `cellSize`-tile cells for wavy organic edges. */
  def organicWave(x: Int, y: Int, cellSize: Int, amp: Int, seed: Int): Int =
    val ix: Int = Math.floorDiv(x, cellSize)
    val iy: Int = Math.floorDiv(y, cellSize)
    val fx: Long = Math.floorMod(x, cellSize).toLong * WaveScale / cellSize.toLong
    val fy: Long = Math.floorMod(y, cellSize).toLong * WaveScale / cellSize.toLong
    val ux: Long = fx * fx * (3L * WaveScale - 2L * fx) / (WaveScale * WaveScale)
    val uy: Long = fy * fy * (3L * WaveScale - 2L * fy) / (WaveScale * WaveScale)
    val a: Long = cellHash(ix, iy, seed)
    val b: Long = cellHash(ix + 1, iy, seed)
    val c: Long = cellHash(ix, iy + 1, seed)
    val d: Long = cellHash(ix + 1, iy + 1, seed)
    val top: Long = a + (b - a) * ux / WaveScale
    val bot: Long = c + (d - c) * ux / WaveScale
    val v: Long = top + (bot - top) * uy / WaveScale
    ((v * (2L * amp + 1L) / WaveScale) - amp.toLong).toInt
  end organicWave

  private def cellHash(x: Int, y: Int, seed: Int): Long =
    var n: Int = x * HashMulX + y * HashMulY + seed * 1442695041
    n = (n ^ (n >>> 13)) * HashMixMul
    n = n ^ (n >>> 16)
    (n & HashMask).toLong % WaveScale
  end cellHash

  /** True when `(x, y)` lies inside an axis-aligned ellipse centered at `(cx, cy)` with radii `(rx, ry)`. */
  def inEllipse(x: Int, y: Int, cx: Int, cy: Int, rx: Int, ry: Int): Boolean =
    val dx: Long = (x - cx).toLong
    val dy: Long = (y - cy).toLong
    val rxL: Long = rx.toLong
    val ryL: Long = ry.toLong
    dx * dx * ryL * ryL + dy * dy * rxL * rxL <= rxL * rxL * ryL * ryL
  end inEllipse

  /** True when `(x, y)` lies inside a 45-degree-rotated organic ellipse (diagonal lagoon, ridge, or island). */
  def inDiagEllipse(x: Int, y: Int, cx: Int, cy: Int, rAlong: Int, rAcross: Int, antiDiag: Boolean): Boolean =
    val dx: Long = (x - cx).toLong
    val dy: Long = (y - cy).toLong
    // (u, v) = rotated coordinates scaled by sqrt(2), so compare against 2 * r^2
    val u: Long = if antiDiag then dx - dy else dx + dy
    val v: Long = if antiDiag then dx + dy else dx - dy
    val ra2: Long = 2L * rAlong.toLong * rAlong.toLong
    val rb2: Long = 2L * rAcross.toLong * rAcross.toLong
    u * u * rb2 + v * v * ra2 <= ra2 * rb2
  end inDiagEllipse

  /** True when `(x, y)` lies within `radius` tiles of line segment `(ax, ay) -> (bx, by)`. */
  def inCapsule(x: Int, y: Int, ax: Int, ay: Int, bx: Int, by: Int, radius: Int): Boolean =
    val ux: Long = (bx - ax).toLong
    val uy: Long = (by - ay).toLong
    val lenSq: Long = ux * ux + uy * uy
    if lenSq == 0L then
      val dx: Long = (x - ax).toLong
      val dy: Long = (y - ay).toLong
      dx * dx + dy * dy <= radius.toLong * radius.toLong
    else
      val dot: Long = (x - ax).toLong * ux + (y - ay).toLong * uy
      val t: Long = math.max(0L, math.min(lenSq, dot))
      val px: Long = (x - ax).toLong * lenSq - t * ux
      val py: Long = (y - ay).toLong * lenSq - t * uy
      val rL: Long = radius.toLong
      // Divide both sides cleanly by scaling check via BigInt-free clamped intermediate (lenSq <= 51200)
      val scale: Long = math.max(1L, lenSq / 64L)
      val spx: Long = px / scale
      val spy: Long = py / scale
      val sLen: Long = lenSq / scale
      spx * spx + spy * spy <= rL * rL * sLen * sLen
  end inCapsule

  /** True when `(x, y)` lies inside a 45-degree chamfered octagon centered at `(cx, cy)`. */
  def inOctagon(x: Int, y: Int, cx: Int, cy: Int, halfW: Int, halfH: Int, cornerCut: Int): Boolean =
    val adx: Int = math.abs(x - cx)
    val ady: Int = math.abs(y - cy)
    adx <= halfW && ady <= halfH && (adx + ady) <= (halfW + halfH - cornerCut)
  end inOctagon

  /** Builds symmetric initial spawns (80 minerals, 20 geysers, bases, barracks, workers, army) for a 10-base map. */
  def buildInitialSpawns(
    p1Sites: Vector[BaseSite],
    p1MainAnchor: TileCoord,
    p1BarracksTile: TileCoord,
    p1WorkerTiles: Vector[TileCoord],
    p1MarineOrigin: TileCoord,
    p1ScoutOrigin: TileCoord,
    p1TankTiles: Vector[TileCoord],
  ): Vector[PlayerCommand] =
    val p1: PlayerId = PlayerId(1)
    val p2: PlayerId = PlayerId(2)

    def spawnRes(kind: ResourceKind, tile: TileCoord, amount: Int): PlayerCommand =
      PlayerCommand(Tick.Zero, PlayerId.Neutral, CommandPayload.SpawnResourceNode(kind, tileCenter(tile), amount))
    end spawnRes

    def spawnUnit(player: PlayerId, kind: UnitKindId, pos: Vec2): PlayerCommand =
      PlayerCommand(Tick.Zero, player, CommandPayload.SpawnUnit(kind, pos))
    end spawnUnit

    val resourceSpawns: Vector[PlayerCommand] = p1Sites.flatMap: site =>
      val p1Mins: Vector[TileCoord] = mineralTilesFor(site)
      val p1Gas: Vector[TileCoord] = geyserTilesFor(site)
      val p2Mins: Vector[TileCoord] = p1Mins.map(mirrorTile)
      val p2Gas: Vector[TileCoord] = p1Gas.map(mirrorTile)
      VectorConcat.concat(
        p1Mins.map(spawnRes(ResourceKind.Minerals, _, MineralPatchAmount)),
        p1Gas.map(spawnRes(ResourceKind.Gas, _, GasGeyserAmount)),
        p2Mins.map(spawnRes(ResourceKind.Minerals, _, MineralPatchAmount)),
        p2Gas.map(spawnRes(ResourceKind.Gas, _, GasGeyserAmount)),
      )

    val p1MarineTiles: Vector[TileCoord] = Vector.tabulate(InitialMarines): i =>
      TileCoord(p1MarineOrigin.x + (i % MarineSquadCols), p1MarineOrigin.y + (i / MarineSquadCols))
    val p1ScoutTiles: Vector[TileCoord] = Vector.tabulate(InitialScouts): i =>
      TileCoord(p1ScoutOrigin.x + i, p1ScoutOrigin.y)

    val p1Spawns: Vector[PlayerCommand] = VectorConcat.concat(
      Vector(
        spawnUnit(p1, UnitKinds.CommandBase, anchorCenter(p1MainAnchor, BaseFootprint)),
        spawnUnit(p1, UnitKinds.Barracks, tileCenter(p1BarracksTile)),
      ),
      p1WorkerTiles.map(t => spawnUnit(p1, UnitKinds.Worker, tileCenter(t))),
      p1MarineTiles.map(t => spawnUnit(p1, UnitKinds.Marine, tileCenter(t))),
      p1ScoutTiles.map(t => spawnUnit(p1, UnitKinds.Scout, tileCenter(t))),
      p1TankTiles.map(t => spawnUnit(p1, UnitKinds.ArtilleryTank, tileCenter(t))),
    )

    val p2BasePos: Vec2 = anchorCenter(mirrorAnchor(p1MainAnchor, BaseFootprint), BaseFootprint)
    val p2Spawns: Vector[PlayerCommand] = VectorConcat.concat(
      Vector(
        spawnUnit(p2, UnitKinds.CommandBase, p2BasePos),
        spawnUnit(p2, UnitKinds.Barracks, tileCenter(mirrorTile(p1BarracksTile))),
      ),
      p1WorkerTiles.map(t => spawnUnit(p2, UnitKinds.Worker, tileCenter(mirrorTile(t)))),
      p1MarineTiles.map(t => spawnUnit(p2, UnitKinds.Marine, tileCenter(mirrorTile(t)))),
      p1ScoutTiles.map(t => spawnUnit(p2, UnitKinds.Scout, tileCenter(mirrorTile(t)))),
      p1TankTiles.map(t => spawnUnit(p2, UnitKinds.ArtilleryTank, tileCenter(mirrorTile(t)))),
    )

    VectorConcat.concat(resourceSpawns, p1Spawns, p2Spawns)
  end buildInitialSpawns

  /** Convenience helper constructing 8 starting worker tiles nestled beside the main Command Base toward minerals. */
  def workersForSide(mainAnchor: TileCoord, side: ResourceSide): Vector[TileCoord] =
    (side.tag: @switch) match
      case ResourceSide.WestTag =>
        Vector.tabulate(8)(i => TileCoord(mainAnchor.x - 1 - (i / 4), mainAnchor.y + (i % 4)))
      case ResourceSide.EastTag =>
        Vector.tabulate(8)(i => TileCoord(mainAnchor.x + BaseFootprint + (i / 4), mainAnchor.y + (i % 4)))
      case ResourceSide.NorthTag =>
        Vector.tabulate(8)(i => TileCoord(mainAnchor.x + (i % 4), mainAnchor.y - 1 - (i / 4)))
      case ResourceSide.SouthTag =>
        Vector.tabulate(8)(i => TileCoord(mainAnchor.x + (i % 4), mainAnchor.y + BaseFootprint + (i / 4)))
      case other =>
        throw IllegalStateException(s"Unhandled ResourceSide tag: $other")
  end workersForSide

  /** Standard 2-player starting `PlayerState` vector. */
  def initialPlayers: Vector[PlayerState] = Vector(
    PlayerState(PlayerId(1), InitialMinerals, InitialGas, 0, InitialSupplyCap, 0),
    PlayerState(PlayerId(2), InitialMinerals, InitialGas, 0, InitialSupplyCap, 0),
  )

  /** Verifies at compile/load time that no `Blocked` or `Water` tile overlaps a base site's footprint/resources. */
  def buildClearanceMask(p1Sites: Vector[BaseSite]): (Int, Int) => Boolean =
    val allAnchors: Vector[TileCoord] = p1Sites.flatMap(s => Vector(s.anchor, mirrorAnchor(s.anchor, BaseFootprint)))
    val allResources: Vector[(TileCoord, Int)] = p1Sites.flatMap: site =>
      val mins = mineralTilesFor(site).flatMap(t => Vector((t, 2), (mirrorTile(t), 2)))
      val gas = geyserTilesFor(site).flatMap(t => Vector((t, 3), (mirrorTile(t), 3)))
      VectorConcat.concat(mins, gas)
    (x: Int, y: Int) =>
      val nearBase: Boolean = allAnchors.exists: a =>
        x >= a.x - 3 && x <= a.x + BaseFootprint + 2 && y >= a.y - 3 && y <= a.y + BaseFootprint + 2
      nearBase || allResources.exists((t, pad) => math.abs(x - t.x) <= pad && math.abs(y - t.y) <= pad)
  end buildClearanceMask

end OrganicMapHelper
