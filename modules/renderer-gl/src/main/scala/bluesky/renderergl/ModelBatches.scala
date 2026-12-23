package bluesky.renderergl

/** One frame's model instances, grouped by model so each model is a single instanced draw.
  *
  * Reuses the 12-float `InstanceBatch` record with this meaning:
  * `x, y, z, scale | team r, g, b, opacity | heading, unused, part yaw, built fraction`.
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
    batches(model).push(x, y, z, scale, team.r, team.g, team.b, opacity, heading, 0, partYaw, built)
  end push

end ModelBatches

object ModelBatches:
  private inline val InitialCapacity = 64
end ModelBatches

/** Linear-light RGB replacing the `Team` material of a model. */
final case class TeamColor(r: Float, g: Float, b: Float)
