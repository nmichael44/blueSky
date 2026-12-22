package bluesky.ui

import bluesky.core.model.{ EntityBase, Projectile }
import bluesky.engine.RenderFrame

/** Pure linear interpolation helpers bridging 20 Hz simulation ticks to 60–144 FPS rendering. */
object Interpolation:
  private inline val MinAlpha = 0.0
  private inline val MaxAlpha = 1.0

  def computeAlpha(nowNanos: Long, tickTimeNanos: Long, tickDurationNanos: Long): Double =
    if tickDurationNanos <= 0L then MaxAlpha
    else
      val elapsed: Long = nowNanos - tickTimeNanos
      val raw: Double = elapsed.toDouble / tickDurationNanos.toDouble
      Math.clamp(raw, MinAlpha, MaxAlpha)
  end computeAlpha

  def interpolatedPosition(
    entityId: Int,
    currBase: EntityBase,
    frame: RenderFrame,
    alpha: Double,
  ): (Double, Double) =
    val currX: Double = currBase.transform.position.x.toDouble
    val currY: Double = currBase.transform.position.y.toDouble
    frame.previous.entities.get(entityId) match
      case Some(prevBase) =>
        val prevX: Double = prevBase.transform.position.x.toDouble
        val prevY: Double = prevBase.transform.position.y.toDouble
        val ix: Double = prevX + (currX - prevX) * alpha
        val iy: Double = prevY + (currY - prevY) * alpha
        (ix, iy)
      case None =>
        (currX, currY)
  end interpolatedPosition

  /** Interpolates a projectile between its previous and current tick positions (current only if newly spawned). */
  def interpolatedProjectilePosition(
    projectileId: Int,
    curr: Projectile,
    frame: RenderFrame,
    alpha: Double,
  ): (Double, Double) =
    val currX: Double = curr.position.x.toDouble
    val currY: Double = curr.position.y.toDouble
    frame.previous.projectiles.get(projectileId) match
      case Some(prev) =>
        val prevX: Double = prev.position.x.toDouble
        val prevY: Double = prev.position.y.toDouble
        (prevX + (currX - prevX) * alpha, prevY + (currY - prevY) * alpha)
      case None =>
        (currX, currY)
  end interpolatedProjectilePosition

end Interpolation
