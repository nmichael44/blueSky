package bluesky.renderergl

/** One frame's model instances, grouped by model so each model is a single instanced draw.
  *
  * Reuses the 16-float `InstanceBatch` record with this meaning:
  * `x, y, z, scale | team r, g, b, opacity | cos and sin of heading, cos and sin of part yaw | built fraction, unused`.
  */
final class ModelBatches:
  import ModelBatches.*

  private val batches: Array[InstanceBatch] = Array.fill(ModelLibrary.Count)(new InstanceBatch(InitialCapacity))

  def batchFor(model: Int): InstanceBatch = batches(model)

  def totalCount: Int = batches.iterator.map(_.count).sum

  def clear(): Unit =
    batches.foreach(_.clear())
  end clear

  /** Adds one instance. `built` below 1 shows only that share of the model's height; `opacity` below 1 is a ghost. */
  def push(
    model: Int,
    x: Float,
    y: Float,
    z: Float,
    scale: Float,
    team: TeamColor,
    opacity: Float,
    heading: Float,
    partYaw: Float,
    built: Float,
  ): Unit =
    val headingCos: Float = math.cos(heading.toDouble).toFloat
    val headingSin: Float = math.sin(heading.toDouble).toFloat
    val partCos: Float = math.cos(partYaw.toDouble).toFloat
    val partSin: Float = math.sin(partYaw.toDouble).toFloat
    batches(model).pushRecord(
      x,
      y,
      z,
      scale,
      team.r,
      team.g,
      team.b,
      opacity,
      headingCos,
      headingSin,
      partCos,
      partSin,
      built,
    )
  end push

end ModelBatches

object ModelBatches:
  private inline val InitialCapacity = 64
end ModelBatches

/** Linear-light RGB replacing the `Team` material of a model. */
final case class TeamColor(r: Float, g: Float, b: Float)
