package bluesky.renderergl

import bluesky.ui.TerrainHeight

/** Large-scale pattern of what covers open ground, shared by the terrain material and by the plants standing on it. */
object GroundCover:
  private inline val VegetationFrequency = 0.085
  private inline val PavingFrequency = 0.07
  private inline val PavingShift = 71.3
  private inline val Octaves = 3
  private inline val OctaveGain = 0.5
  private inline val OctaveScale = 2.1
  private inline val OctaveShift = 13.7

  /** 0 (bare soil) to 1 (fully overgrown, or snowed in on winter maps). */
  def vegetationAt(x: Double, y: Double): Float =
    contrast(fractalNoise(x * VegetationFrequency, y * VegetationFrequency), 0.40, 0.58)
  end vegetationAt

  /** 0 (natural ground) to 1 (paved with old flagstones). */
  def pavingAt(x: Double, y: Double): Float =
    contrast(fractalNoise(x * PavingFrequency + PavingShift, y * PavingFrequency - PavingShift), 0.54, 0.66)
  end pavingAt

  private def contrast(value: Double, low: Double, high: Double): Float =
    val t: Double = Math.clamp((value - low) / (high - low), 0.0, 1.0)
    (t * t * (3.0 - 2.0 * t)).toFloat
  end contrast

  private def fractalNoise(x: Double, y: Double): Double =
    var sum: Double = 0.0
    var total: Double = 0.0
    var gain: Double = 1.0
    var px: Double = x
    var py: Double = y
    var octave: Int = 0
    while octave < Octaves do
      sum += TerrainHeight.smoothNoise(px, py) * gain
      total += gain
      gain *= OctaveGain
      px = px * OctaveScale + OctaveShift
      py = py * OctaveScale - OctaveShift
      octave += 1
    sum / total
  end fractalNoise

end GroundCover
