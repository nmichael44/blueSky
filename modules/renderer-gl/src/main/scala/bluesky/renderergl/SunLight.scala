package bluesky.renderergl

/** The single directional light and the matrix that renders the scene from its point of view for shadows. */
object SunLight:
  inline val ShadowMapSize = 4096
  private inline val MaxCasterHeight = 3.5
  private inline val PaddingTiles = 2.0
  private inline val CasterDepthTiles = 16.0
  private inline val ExtentStepTiles = 0.5

  private final case class Axis(x: Double, y: Double, z: Double):
    def dot(px: Double, py: Double, pz: Double): Double = x * px + y * py + z * pz
    def cross(o: Axis): Axis = Axis(y * o.z - z * o.y, z * o.x - x * o.z, x * o.y - y * o.x)
    def normalized: Axis =
      val length: Double = math.sqrt(dot(x, y, z))
      Axis(x / length, y / length, z / length)
    end normalized
  end Axis

  // From the south-west and above, so the sides facing the camera are lit and shadows fall away from it.
  private val TowardSun: Axis = Axis(-0.50, 0.42, 0.80).normalized
  private val Forward: Axis = Axis(-TowardSun.x, -TowardSun.y, -TowardSun.z)
  private val Right: Axis = Forward.cross(Axis(0.0, 0.0, 1.0)).normalized
  private val Up: Axis = Right.cross(Forward)

  val DirectionX: Float = TowardSun.x.toFloat
  val DirectionY: Float = TowardSun.y.toFloat
  val DirectionZ: Float = TowardSun.z.toFloat

  /** Column-major orthographic matrix covering terrain and models standing on the visible ground `footprint`. */
  def viewProjection(footprint: Vector[(Double, Double)], maxGroundHeight: Double = 0.0): Array[Float] =
    val topZ: Double = math.max(0.0, maxGroundHeight) + MaxCasterHeight
    val points: Vector[(Double, Double, Double)] =
      footprint.flatMap((x, y) => Vector((x, y, 0.0), (x, y, topZ)))
    val (rightScale, rightOffset) = fit(points, Right)
    val (upScale, upOffset) = fit(points, Up)

    val depths: Vector[Double] = points.map((x, y, z) => Forward.dot(x, y, z))
    val near: Double = depths.min - CasterDepthTiles
    val far: Double = depths.max + PaddingTiles
    val depthScale: Double = 2.0 / (far - near)
    val depthOffset: Double = -(far + near) / (far - near)
    Array(
      (Right.x * rightScale).toFloat,
      (Up.x * upScale).toFloat,
      (Forward.x * depthScale).toFloat,
      0.0f,
      (Right.y * rightScale).toFloat,
      (Up.y * upScale).toFloat,
      (Forward.y * depthScale).toFloat,
      0.0f,
      (Right.z * rightScale).toFloat,
      (Up.z * upScale).toFloat,
      (Forward.z * depthScale).toFloat,
      0.0f,
      rightOffset.toFloat,
      upOffset.toFloat,
      depthOffset.toFloat,
      1.0f,
    )
  end viewProjection

  /** Scale and offset mapping the points' extent along `axis` to clip space.
    *
    * The range moves only in whole shadow texels, otherwise shadow edges would shimmer while the camera pans.
    */
  private def fit(points: Vector[(Double, Double, Double)], axis: Axis): (Double, Double) =
    val along: Vector[Double] = points.map((x, y, z) => axis.dot(x, y, z))
    val low: Double = along.min - PaddingTiles
    val extent: Double = math.ceil((along.max + PaddingTiles - low) / ExtentStepTiles + 1.0) * ExtentStepTiles
    val texel: Double = extent / ShadowMapSize
    val snappedLow: Double = math.floor(low / texel) * texel
    (2.0 / extent, -2.0 * snappedLow / extent - 1.0)
  end fit

end SunLight
