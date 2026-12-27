package bluesky.ui

import bluesky.core.model.GameState
import scala.collection.mutable

/** Renderer-local cache of each in-flight projectile's launch origin and terrain-clearing arc so shells fly along
  * smooth ballistic paths over uneven terrain, rock walls, and moving targets.
  */
final class ProjectileArcCache:
  import ProjectileArcCache.*

  private val launches: mutable.HashMap[Int, LaunchOrigin] = mutable.HashMap.empty

  /** Drops entries for projectiles that have already impacted and left `state`. */
  def prune(state: GameState): Unit =
    if launches.nonEmpty then launches.filterInPlace((id, _) => state.projectiles.contains(id))
  end prune

  /** Records the launch origin and initial arc for `rawId` if it has not been seen yet (e.g. while in the fog). */
  def recordLaunch(
    rawId: Int,
    sx: Double,
    sy: Double,
    tx: Double,
    ty: Double,
    terrain: TerrainHeight,
  ): Unit =
    if !launches.contains(rawId) then
      launches.put(rawId, buildInitialArc(sx, sy, tx, ty, terrain))
  end recordLaunch

  /** Returns `(zNow, nextX, nextY, zNext)` for projectile `rawId` at interpolated `(sx, sy)` heading to `(tx, ty)`. */
  def sampleArc(
    rawId: Int,
    sx: Double,
    sy: Double,
    tx: Double,
    ty: Double,
    terrain: TerrainHeight,
  ): (Double, Double, Double, Double) =
    val origin: LaunchOrigin = launches.get(rawId) match
      case Some(existing) =>
        val targetShift: Double = math.hypot(tx - existing.targetX, ty - existing.targetY)
        if targetShift > TargetMoveThreshold then
          val currentZ: Double = arcHeightAt(existing, sx, sy, terrain)
          val updated: LaunchOrigin = retargetArc(existing, sx, sy, currentZ, tx, ty, terrain)
          launches.put(rawId, updated)
          updated
        else existing
      case None =>
        val initial: LaunchOrigin = buildInitialArc(sx, sy, tx, ty, terrain)
        launches.put(rawId, initial)
        initial

    val zNow: Double = arcHeightAt(origin, sx, sy, terrain)
    val dx: Double = tx - sx
    val dy: Double = ty - sy
    val rem: Double = math.hypot(dx, dy)
    val (nx, ny) =
      if rem > LookaheadStepTiles then
        val scale: Double = LookaheadStepTiles / rem
        (sx + dx * scale, sy + dy * scale)
      else (tx, ty)
    val zNext: Double = arcHeightAt(origin, nx, ny, terrain)
    (zNow, nx, ny, zNext)
  end sampleArc

  def trackedCount: Int = launches.size

end ProjectileArcCache

object ProjectileArcCache:
  inline val BaseFlightHeight = 0.6
  inline val MinTerrainClearance = 0.35
  private inline val ArcBoostPerTile = 0.14
  private inline val MaxArcBoost = 1.6
  private inline val MaxExtraArcBoost = 3.5
  // Steepest 1.5-tile cliff sub-cell rises <= 6.0 tiles/tile (1.5 over 0.25 tiles);
  // half a 0.025-tile scan step (0.0125) can miss at most 0.075 tiles, covered by the 0.08 margin.
  private inline val PathSampleStep = 0.025
  private inline val ArcClearanceMargin = 0.08
  private inline val MinPathSamples = 16
  private inline val MinLoftFactor = 0.1
  private inline val TargetMoveThreshold = 0.25
  private inline val MinOffsetSpan = 1e-3
  private inline val LookaheadStepTiles = 0.25
  private inline val MinArcDist = 1e-4

  private final case class LaunchOrigin(
    x: Double,
    y: Double,
    z: Double,
    targetX: Double,
    targetY: Double,
    targetZ: Double,
    totalDist: Double,
    basePeak: Double,
    extraPeak: Double,
    heightOffset: Double,
    offsetStart: Double,
  )

  private def endpointHeight(x: Double, y: Double, terrain: TerrainHeight): Double =
    val base: Double = terrain.surfaceHeightAt(x, y) + BaseFlightHeight
    if terrain.isFlat then base
    else math.max(base, terrain.airFloorAt(x, y) + MinTerrainClearance + ArcClearanceMargin)
  end endpointHeight

  /** Concave, faster-rising loft curve `1 - (1 - sin(pi * t))^2` with bounded slope `2 * pi` at both ends. */
  private def loftShape(progress: Double): Double =
    val oneMinusSin: Double = 1.0 - math.sin(progress * math.Pi)
    1.0 - oneMinusSin * oneMinusSin
  end loftShape

  private def progressAt(targetX: Double, targetY: Double, totalDist: Double, px: Double, py: Double): Double =
    if totalDist > MinArcDist then Math.clamp(1.0 - math.hypot(targetX - px, targetY - py) / totalDist, 0.0, 1.0)
    else 1.0
  end progressAt

  private def ballisticHeight(origin: LaunchOrigin, px: Double, py: Double): Double =
    val p: Double = progressAt(origin.targetX, origin.targetY, origin.totalDist, px, py)
    val linear: Double = origin.z + (origin.targetZ - origin.z) * p
    val base: Double = linear + math.sin(p * math.Pi) * origin.basePeak + loftShape(p) * origin.extraPeak
    val offset: Double =
      if origin.heightOffset == 0.0 then 0.0
      else if p <= origin.offsetStart then origin.heightOffset
      else origin.heightOffset * ((1.0 - p) / (1.0 - origin.offsetStart))
    base + offset
  end ballisticHeight

  private def arcHeightAt(origin: LaunchOrigin, px: Double, py: Double, terrain: TerrainHeight): Double =
    math.max(ballisticHeight(origin, px, py), terrain.airFloorAt(px, py) + MinTerrainClearance)
  end arcHeightAt

  private def buildInitialArc(
    ox: Double,
    oy: Double,
    tx: Double,
    ty: Double,
    terrain: TerrainHeight,
  ): LaunchOrigin =
    val oz: Double = endpointHeight(ox, oy, terrain)
    val tz: Double = endpointHeight(tx, ty, terrain)
    val totalDist: Double = math.hypot(tx - ox, ty - oy)
    val basePeak: Double = math.min(MaxArcBoost, totalDist * ArcBoostPerTile)
    val extraPeak: Double =
      if terrain.isFlat || totalDist <= MinArcDist then 0.0
      else computeExtraPeak(oz, ox, oy, tx, ty, tz, totalDist, basePeak, p0 = 0.0, anchorZ = oz, terrain)
    LaunchOrigin(ox, oy, oz, tx, ty, tz, totalDist, basePeak, extraPeak, heightOffset = 0.0, offsetStart = 0.0)
  end buildInitialArc

  private def retargetArc(
    existing: LaunchOrigin,
    sx: Double,
    sy: Double,
    currentZ: Double,
    tx: Double,
    ty: Double,
    terrain: TerrainHeight,
  ): LaunchOrigin =
    val ox: Double = existing.x
    val oy: Double = existing.y
    val oz: Double = existing.z
    val tz: Double = endpointHeight(tx, ty, terrain)
    val totalDist: Double = math.hypot(tx - ox, ty - oy)
    val basePeak: Double = math.min(MaxArcBoost, totalDist * ArcBoostPerTile)
    val p0: Double = progressAt(tx, ty, totalDist, sx, sy)
    val canBlend: Boolean = 1.0 - p0 > MinOffsetSpan
    val extraPeak: Double =
      if terrain.isFlat || totalDist <= MinArcDist || !canBlend then 0.0
      else computeExtraPeak(oz, sx, sy, tx, ty, tz, totalDist, basePeak, p0, currentZ, terrain)
    val (heightOffset, offsetStart) =
      if canBlend then
        val rawAtP0: Double =
          oz + (tz - oz) * p0 + math.sin(p0 * math.Pi) * basePeak + loftShape(p0) * extraPeak
        (currentZ - rawAtP0, p0)
      else (0.0, 1.0)
    LaunchOrigin(ox, oy, oz, tx, ty, tz, totalDist, basePeak, extraPeak, heightOffset, offsetStart)
  end retargetArc

  private def computeExtraPeak(
    oz: Double,
    startX: Double,
    startY: Double,
    tx: Double,
    ty: Double,
    tz: Double,
    totalDist: Double,
    basePeak: Double,
    p0: Double,
    anchorZ: Double,
    terrain: TerrainHeight,
  ): Double =
    val remDist: Double = math.hypot(tx - startX, ty - startY)
    val steps: Int = math.max(MinPathSamples, math.ceil(remDist / PathSampleStep).toInt)
    val baseAtP0: Double = oz + (tz - oz) * p0 + math.sin(p0 * math.Pi) * basePeak
    val baseDelta: Double = anchorZ - baseAtP0
    val loftAtP0: Double = loftShape(p0)
    val invSpan: Double = 1.0 / (1.0 - p0)
    var maxExtra: Double = 0.0
    var i: Int = 1
    while i < steps do
      val u: Double = i.toDouble / steps.toDouble
      val px: Double = startX + (tx - startX) * u
      val py: Double = startY + (ty - startY) * u
      val p: Double = progressAt(tx, ty, totalDist, px, py)
      val w: Double = if p <= p0 then 1.0 else (1.0 - p) * invSpan
      val baseAtP: Double = oz + (tz - oz) * p + math.sin(p * math.Pi) * basePeak + baseDelta * w
      val effLoft: Double = loftShape(p) - loftAtP0 * w
      val required: Double = terrain.airFloorAt(px, py) + MinTerrainClearance + ArcClearanceMargin
      val deficit: Double = required - baseAtP
      if deficit > 0.0 && effLoft > MinLoftFactor then
        val needed: Double = deficit / effLoft
        if needed > maxExtra then maxExtra = needed
      i += 1
    math.min(MaxExtraArcBoost, maxExtra)
  end computeExtraPeak
end ProjectileArcCache
