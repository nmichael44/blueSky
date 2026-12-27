package bluesky.renderergl

import java.nio.{ ByteBuffer, ByteOrder }
import java.nio.charset.StandardCharsets

/** Triangle mesh of one model in the game's axes: `x` forward, `y` to the model's right, `z` up, in tiles.
  *
  * Materials are baked into the vertices, so a model draws in a single call. Parts under a node named in
  * `ModelMesh.YawPartNames` can turn around the vertical axis through `(yawPivotX, yawPivotY)`.
  */
final class ModelMesh(
  val vertices: Array[Float],
  val indices: Array[Int],
  val yawPivotX: Float,
  val yawPivotY: Float,
  val height: Float,
):
  def vertexCount: Int = vertices.length / ModelMesh.FloatsPerVertex
end ModelMesh

object ModelMesh:
  /** position 3, normal 3, color 3, tint mask 1, metallic 1, roughness 1, emission 1, yaw weight 1 */
  inline val FloatsPerVertex = 14
  inline val BytesPerVertex = FloatsPerVertex * 4

  // Values of the tint mask: what the color of an instance applies to
  inline val Untinted = 0.0f
  inline val TeamColored = 1.0f
  inline val Leaf = 2.0f
  inline val Stone = 3.0f

  private inline val TeamMaterial = "Team"
  private inline val LeafMaterialPrefix = "Leaf"
  private inline val StoneMaterialPrefix = "Stone"
  private inline val EmissiveExtension = "KHR_materials_emissive_strength"
  private inline val GlbMagic = 0x46546c67
  private inline val HeaderBytes = 12
  private inline val ChunkHeaderBytes = 8
  private inline val UnsignedByteType = 5121
  private inline val UnsignedShortType = 5123
  private inline val UnsignedIntType = 5125
  private inline val FloatType = 5126
  private inline val FloatBytes = 4
  private inline val Vec3Floats = 3
  private inline val DefaultFactor = 1.0

  private val YawPartNames: Set[String] = Set("turret", "radar")

  private final case class Material(
    r: Float,
    g: Float,
    b: Float,
    tintMask: Float,
    metallic: Float,
    roughness: Float,
    emission: Float,
  )

  private final case class Offset(x: Double, y: Double, z: Double)

  /** Parses a binary glTF 2.0 file as exported by the scripts in `tools/assets`.
    *
    * Supports what those scripts write: one buffer, tightly packed float positions and normals, indexed triangles and
    * nodes that only translate. Anything else throws rather than rendering wrongly.
    */
  def parseGlb(bytes: Array[Byte], label: String): ModelMesh =
    val buffer: ByteBuffer = ByteBuffer.wrap(bytes).order(ByteOrder.LITTLE_ENDIAN).nn
    if bytes.length < HeaderBytes + ChunkHeaderBytes || buffer.getInt(0) != GlbMagic then
      throw IllegalStateException(s"Not a binary glTF file: $label")
    val jsonBytes: Int = buffer.getInt(HeaderBytes)
    val jsonStart: Int = HeaderBytes + ChunkHeaderBytes
    val root: Json = Json.parse(new String(bytes, jsonStart, jsonBytes, StandardCharsets.UTF_8))
    new Reader(root, buffer, jsonStart + jsonBytes + ChunkHeaderBytes, label).read()
  end parseGlb

  /** Accumulates every node's primitives into one mesh; used once per file. */
  private final class Reader(root: Json, buffer: ByteBuffer, binaryStart: Int, label: String):
    private val nodes: Vector[Json] = root("nodes").asVector
    private val meshes: Vector[Json] = root("meshes").asVector
    private val accessors: Vector[Json] = root("accessors").asVector
    private val bufferViews: Vector[Json] = root("bufferViews").asVector
    private val materials: Vector[Material] = root("materials").asVector.map(readMaterial)

    private val vertices = Array.newBuilder[Float]
    private val indices = Array.newBuilder[Int]
    private var vertexCount: Int = 0
    private var yawPivot: Option[Offset] = None
    private var height: Double = 0.0

    def read(): ModelMesh =
      val scene: Json = root("scenes").asVector(root("scene").asInt)
      scene("nodes").asVector.foreach(n => readNode(nodes(n.asInt), Offset(0.0, 0.0, 0.0), turning = false))
      val pivot: Offset = yawPivot.getOrElse(Offset(0.0, 0.0, 0.0))
      new ModelMesh(vertices.result(), indices.result(), pivot.x.toFloat, pivot.y.toFloat, height.toFloat)
    end read

    private def readNode(node: Json, parent: Offset, turning: Boolean): Unit =
      if Vector("rotation", "scale", "matrix").exists(node.get(_).isDefined) then
        throw IllegalStateException(s"$label: only translated nodes are supported")
      // glTF is y-up with z toward the viewer, which is exactly the game's (x, height, south)
      val offset: Offset = node.get("translation").map(_.asVector.map(_.asDouble)) match
        case Some(t) => Offset(parent.x + t(0), parent.y + t(2), parent.z + t(1))
        case None    => parent
      val startsTurning: Boolean = node.get("name").exists(n => YawPartNames.contains(n.asString))
      if startsTurning then yawPivot = Some(offset)
      val turns: Boolean = turning || startsTurning
      node.get("mesh").foreach: mesh =>
        meshes(mesh.asInt)("primitives").asVector.foreach(readPrimitive(_, offset, if turns then 1.0f else 0.0f))
      node.get("children").foreach(_.asVector.foreach(c => readNode(nodes(c.asInt), offset, turns)))
    end readNode

    private def readPrimitive(primitive: Json, offset: Offset, yawWeight: Float): Unit =
      val attributes: Json = primitive("attributes")
      val material: Material = materials(primitive("material").asInt)
      val positions: Json = accessors(attributes("POSITION").asInt)
      val count: Int = positions("count").asInt
      val positionStart: Int = vec3Start(positions)
      val normalStart: Int = vec3Start(accessors(attributes("NORMAL").asInt))

      var i: Int = 0
      while i < count do
        val p: Int = positionStart + i * Vec3Floats * FloatBytes
        val n: Int = normalStart + i * Vec3Floats * FloatBytes
        val z: Double = buffer.getFloat(p + FloatBytes) + offset.z
        height = math.max(height, z)
        vertices += (buffer.getFloat(p) + offset.x).toFloat
        vertices += (buffer.getFloat(p + 2 * FloatBytes) + offset.y).toFloat
        vertices += z.toFloat
        vertices += buffer.getFloat(n)
        vertices += buffer.getFloat(n + 2 * FloatBytes)
        vertices += buffer.getFloat(n + FloatBytes)
        vertices += material.r
        vertices += material.g
        vertices += material.b
        vertices += material.tintMask
        vertices += material.metallic
        vertices += material.roughness
        vertices += material.emission
        vertices += yawWeight
        i += 1

      readIndices(accessors(primitive("indices").asInt))
      vertexCount += count
    end readPrimitive

    private def readIndices(accessor: Json): Unit =
      val start: Int = dataStart(accessor)
      val componentType: Int = accessor("componentType").asInt
      val count: Int = accessor("count").asInt
      var i: Int = 0
      while i < count do
        val index: Int = componentType match
          case UnsignedByteType  => buffer.get(start + i) & 0xff
          case UnsignedShortType => buffer.getShort(start + i * 2) & 0xffff
          case UnsignedIntType   => buffer.getInt(start + i * 4)
          case other             => throw IllegalStateException(s"$label: unsupported index type $other")
        indices += vertexCount + index
        i += 1
    end readIndices

    private def vec3Start(accessor: Json): Int =
      if accessor("componentType").asInt != FloatType || accessor("type").asString != "VEC3" then
        throw IllegalStateException(s"$label: positions and normals must be float VEC3")
      dataStart(accessor)
    end vec3Start

    private def dataStart(accessor: Json): Int =
      val view: Json = bufferViews(accessor("bufferView").asInt)
      if view.get("byteStride").isDefined then throw IllegalStateException(s"$label: interleaved data is unsupported")
      binaryStart + view.get("byteOffset").fold(0)(_.asInt) + accessor.get("byteOffset").fold(0)(_.asInt)
    end dataStart

    private def readMaterial(material: Json): Material =
      val pbr: Json = material("pbrMetallicRoughness")
      val color: Vector[Double] = pbr("baseColorFactor").asVector.map(_.asDouble)
      val emission: Double =
        if material.get("emissiveFactor").isEmpty then 0.0
        else
          material
            .get("extensions")
            .flatMap(_.get(EmissiveExtension))
            .fold(DefaultFactor)(_("emissiveStrength").asDouble)
      Material(
        r = color(0).toFloat,
        g = color(1).toFloat,
        b = color(2).toFloat,
        tintMask = tintMaskOf(material("name").asString),
        metallic = pbr.get("metallicFactor").fold(DefaultFactor)(_.asDouble).toFloat,
        roughness = pbr.get("roughnessFactor").fold(DefaultFactor)(_.asDouble).toFloat,
        emission = emission.toFloat,
      )
    end readMaterial

    private def tintMaskOf(materialName: String): Float =
      if materialName == TeamMaterial then TeamColored
      else if materialName.startsWith(LeafMaterialPrefix) then Leaf
      else if materialName.startsWith(StoneMaterialPrefix) then Stone
      else Untinted
    end tintMaskOf

  end Reader

end ModelMesh
