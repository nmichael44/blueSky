package bluesky.ui

import bluesky.core.model.GameState
import scala.collection.mutable

/** Renderer-local cache of each in-flight projectile's launch point so shells fly along smooth ballistic arcs over
  * uneven terrain instead of snapping vertically over cliffs and rock walls.
  */
final class ProjectileArcCache:
  import ProjectileArcCache.*

  private val launches: mutable.HashMap[Int, LaunchOrigin] = mutable.HashMap.empty

  /** Drops entries for projectiles that have already impacted and left `state`. */
  def prune(state: GameState): Unit =
    if launches.nonEmpty then launches.filterInPlace((id, _) => state.projectiles.contains(id))
  end prune

  /** Returns `(zNow, nextX, nextY, zNext)` for projectile `rawId` at interpolated `(sx, sy)` heading to `(tx, ty)`. */
  def sampleArc(
    rawId: Int,
    sx: Double,
    sy: Double,
    tx: Double,
    ty: Double,
    terrain: TerrainHeight,
  ): (Double, Double, Double, Double) =
    val origin: LaunchOrigin = launches.getOrElseUpdate(
      rawId,
      LaunchOrigin(sx, sy, terrain.surfaceHeightAt(sx, sy) + BaseFlightHeight),
    )
    val targetZ: Double = terrain.surfaceHeightAt(tx, ty) + BaseFlightHeight
    val totalDist: Double = math.hypot(tx - origin.x, ty - origin.y)
    val arcPeak: Double = math.min(MaxArcBoost, totalDist * ArcBoostPerTile)

    def arcHeightAt(px: Double, py: Double): Double =
      val progress: Double =
        if totalDist > MinArcDist then Math.clamp(1.0 - math.hypot(tx - px, ty - py) / totalDist, 0.0, 1.0)
        else 1.0
      val ballistic: Double = origin.z + (targetZ - origin.z) * progress + math.sin(progress * math.Pi) * arcPeak
      math.max(ballistic, terrain.airFloorAt(px, py) + MinTerrainClearance)
    end arcHeightAt

    val zNow: Double = arcHeightAt(sx, sy)
    val dx: Double = tx - sx
    val dy: Double = ty - sy
    val rem: Double = math.hypot(dx, dy)
    val (nx, ny) =
      if rem > LookaheadStepTiles then
        val scale: Double = LookaheadStepTiles / rem
        (sx + dx * scale, sy + dy * scale)
      else (tx, ty)
    val zNext: Double = arcHeightAt(nx, ny)
    (zNow, nx, ny, zNext)
  end sampleArc

  def trackedCount: Int = launches.size

end ProjectileArcCache

object ProjectileArcCache:
  inline val BaseFlightHeight = 0.6
  private inline val ArcBoostPerTile = 0.14
  private inline val MaxArcBoost = 1.6
  private inline val MinTerrainClearance = 0.35
  private inline val LookaheadStepTiles = 0.25
  private inline val MinArcDist = 1e-4

  private final case class LaunchOrigin(x: Double, y: Double, z: Double)
end ProjectileArcCache
