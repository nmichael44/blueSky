package bluesky.renderergl

import bluesky.ui.Camera
import org.lwjgl.opengl.GL46C.*

/** Draws all 3D models with one instanced call per model, once into the shadow map and once into the scene.
  *
  * Every model lives in one shared vertex and index buffer. Instance data comes from the caller's `InstanceRingBuffer`.
  */
final class GlModelRenderer private (
  sceneProgram: Int,
  shadowProgram: Int,
  vao: Int,
  vertexBuffer: Int,
  indexBuffer: Int,
  shadowFramebuffer: Int,
  val shadowTexture: Int,
  slices: Vector[GlModelRenderer.MeshSlice],
):
  import GlModelRenderer.*

  /** Attaches this frame's instance buffer; must run before the two draw passes. */
  def attachInstances(instanceVbo: Int): Unit =
    glVertexArrayVertexBuffer(vao, InstanceBinding, instanceVbo, 0L, InstanceBatch.BytesPerInstance)
  end attachInstances

  /** Renders terrain and model depths from the sun into the shadow map. Leaves the shadow framebuffer unbound. */
  def renderShadows(
    lightMatrix: Array[Float],
    models: ModelBatches,
    baseInstanceOf: Int => Int,
    renderTerrainShadows: () => Unit = () => (),
  ): Unit =
    glBindFramebuffer(GL_FRAMEBUFFER, shadowFramebuffer)
    glViewport(0, 0, SunLight.ShadowMapSize, SunLight.ShadowMapSize)
    glClear(GL_DEPTH_BUFFER_BIT)
    renderTerrainShadows()
    glEnable(GL_POLYGON_OFFSET_FILL)
    glPolygonOffset(ShadowSlopeBias, ShadowConstantBias)
    glProgramUniformMatrix4fv(shadowProgram, ViewProjLoc, false, lightMatrix)
    drawAll(shadowProgram, models, baseInstanceOf)
    glDisable(GL_POLYGON_OFFSET_FILL)
    glBindFramebuffer(GL_FRAMEBUFFER, 0)
  end renderShadows

  /** Renders lit, shadowed and fogged models into the current framebuffer. */
  def renderScene(
    camera: Camera,
    worldMatrix: Array[Float],
    lightMatrix: Array[Float],
    models: ModelBatches,
    baseInstanceOf: Int => Int,
    fogTexture: Int,
    fogEnabled: Boolean,
    mapWidth: Int,
    mapHeight: Int,
  ): Unit =
    val (eyeX, eyeY, eyeZ) = camera.eye
    glProgramUniformMatrix4fv(sceneProgram, ViewProjLoc, false, worldMatrix)
    glProgramUniformMatrix4fv(sceneProgram, LightMatrixLoc, false, lightMatrix)
    glProgramUniform3f(sceneProgram, EyeLoc, eyeX.toFloat, eyeY.toFloat, eyeZ.toFloat)
    glProgramUniform3f(sceneProgram, SunLoc, SunLight.DirectionX, SunLight.DirectionY, SunLight.DirectionZ)
    glProgramUniform2f(sceneProgram, MapSizeLoc, mapWidth.toFloat, mapHeight.toFloat)
    glProgramUniform1i(sceneProgram, FogEnabledLoc, if fogEnabled then 1 else 0)
    glBindTextureUnit(FogTextureUnit, fogTexture)
    glBindTextureUnit(ShadowTextureUnit, shadowTexture)
    drawAll(sceneProgram, models, baseInstanceOf)
  end renderScene

  private def drawAll(program: Int, models: ModelBatches, baseInstanceOf: Int => Int): Unit =
    glEnable(GL_DEPTH_TEST)
    glDepthFunc(GL_LESS)
    glDisable(GL_BLEND)
    glUseProgram(program)
    glBindVertexArray(vao)
    slices.indices.foreach: model =>
      val count: Int = models.batchFor(model).count
      if count > 0 then
        val slice: MeshSlice = slices(model)
        glProgramUniform3f(program, ShapeLoc, slice.yawPivotX, slice.yawPivotY, slice.height)
        glDrawElementsInstancedBaseVertexBaseInstance(
          GL_TRIANGLES,
          slice.indexCount,
          GL_UNSIGNED_INT,
          slice.firstIndex.toLong * IndexBytes,
          count,
          slice.baseVertex,
          baseInstanceOf(model),
        )
    glBindVertexArray(0)
    glDisable(GL_DEPTH_TEST)
  end drawAll

  def dispose(): Unit =
    glDeleteProgram(sceneProgram)
    glDeleteProgram(shadowProgram)
    glDeleteFramebuffers(shadowFramebuffer)
    glDeleteTextures(shadowTexture)
    glDeleteVertexArrays(vao)
    glDeleteBuffers(vertexBuffer)
    glDeleteBuffers(indexBuffer)
  end dispose

end GlModelRenderer

object GlModelRenderer:
  // Uniform locations and texture units (match `layout(...)` in the model shaders)
  private inline val MapSizeLoc = 0
  private inline val ViewProjLoc = 1
  private inline val LightMatrixLoc = 2
  private inline val ShapeLoc = 3
  private inline val EyeLoc = 4
  private inline val SunLoc = 5
  private inline val FogEnabledLoc = 6
  private inline val FogTextureUnit = 0
  private inline val ShadowTextureUnit = 1

  private inline val VertexBinding = 0
  private inline val InstanceBinding = 1
  private inline val FirstInstanceAttrib = 4
  private inline val InstanceVec4s = 4
  private inline val FloatBytes = 4
  private inline val IndexBytes = 4
  private inline val ShadowSlopeBias = 1.5f
  private inline val ShadowConstantBias = 3.0f

  /** Float count of each vertex attribute, by location: position, normal, color + team mask, material + yaw weight. */
  private val VertexAttribSizes: Vector[Int] = Vector(3, 3, 4, 4)

  /** Where one model sits in the shared buffers, plus its shape constants. */
  private final case class MeshSlice(
    baseVertex: Int,
    firstIndex: Int,
    indexCount: Int,
    yawPivotX: Float,
    yawPivotY: Float,
    height: Float,
  )

  def create(meshes: Vector[ModelMesh]): GlModelRenderer =
    val scene: Int = GlShaders.compileProgram(GlShaders.ModelVert, GlShaders.ModelFrag, "model")
    val shadow: Int = GlShaders.compileProgram(GlShaders.ModelVert, GlShaders.ModelShadowFrag, "model shadow")

    val baseVertices: Vector[Int] = meshes.scanLeft(0)(_ + _.vertexCount)
    val firstIndices: Vector[Int] = meshes.scanLeft(0)(_ + _.indices.length)
    val slices: Vector[MeshSlice] = meshes.zipWithIndex.map: (mesh, i) =>
      MeshSlice(
        baseVertices(i),
        firstIndices(i),
        mesh.indices.length,
        mesh.yawPivotX,
        mesh.yawPivotY,
        mesh.height,
      )

    val vertexBuffer: Int = glCreateBuffers()
    glNamedBufferStorage(vertexBuffer, Array.concat(meshes.map(_.vertices)*), 0)
    val indexBuffer: Int = glCreateBuffers()
    glNamedBufferStorage(indexBuffer, Array.concat(meshes.map(_.indices)*), 0)

    val vao: Int = glCreateVertexArrays()
    glVertexArrayElementBuffer(vao, indexBuffer)
    glVertexArrayVertexBuffer(vao, VertexBinding, vertexBuffer, 0L, ModelMesh.BytesPerVertex)
    VertexAttribSizes.indices.foreach: attrib =>
      val offset: Int = VertexAttribSizes.take(attrib).sum * FloatBytes
      defineAttrib(vao, attrib, VertexBinding, VertexAttribSizes(attrib), offset)
    glVertexArrayBindingDivisor(vao, InstanceBinding, 1)
    (0 until InstanceVec4s).foreach: i =>
      defineAttrib(vao, FirstInstanceAttrib + i, InstanceBinding, 4, i * 4 * FloatBytes)

    val (framebuffer, texture) = createShadowMap()
    new GlModelRenderer(scene, shadow, vao, vertexBuffer, indexBuffer, framebuffer, texture, slices)
  end create

  private def defineAttrib(vao: Int, attrib: Int, binding: Int, size: Int, offsetBytes: Int): Unit =
    glEnableVertexArrayAttrib(vao, attrib)
    glVertexArrayAttribFormat(vao, attrib, size, GL_FLOAT, false, offsetBytes)
    glVertexArrayAttribBinding(vao, attrib, binding)
  end defineAttrib

  /** Depth-only framebuffer whose texture does hardware depth comparison; outside the map everything is lit. */
  private def createShadowMap(): (Int, Int) =
    val texture: Int = glCreateTextures(GL_TEXTURE_2D)
    glTextureStorage2D(texture, 1, GL_DEPTH_COMPONENT32F, SunLight.ShadowMapSize, SunLight.ShadowMapSize)
    glTextureParameteri(texture, GL_TEXTURE_MIN_FILTER, GL_LINEAR)
    glTextureParameteri(texture, GL_TEXTURE_MAG_FILTER, GL_LINEAR)
    glTextureParameteri(texture, GL_TEXTURE_WRAP_S, GL_CLAMP_TO_BORDER)
    glTextureParameteri(texture, GL_TEXTURE_WRAP_T, GL_CLAMP_TO_BORDER)
    glTextureParameterfv(texture, GL_TEXTURE_BORDER_COLOR, Array(1.0f, 1.0f, 1.0f, 1.0f))
    glTextureParameteri(texture, GL_TEXTURE_COMPARE_MODE, GL_COMPARE_REF_TO_TEXTURE)
    glTextureParameteri(texture, GL_TEXTURE_COMPARE_FUNC, GL_LEQUAL)

    val framebuffer: Int = glCreateFramebuffers()
    glNamedFramebufferTexture(framebuffer, GL_DEPTH_ATTACHMENT, texture, 0)
    glNamedFramebufferDrawBuffer(framebuffer, GL_NONE)
    glNamedFramebufferReadBuffer(framebuffer, GL_NONE)
    val status: Int = glCheckNamedFramebufferStatus(framebuffer, GL_FRAMEBUFFER)
    if status != GL_FRAMEBUFFER_COMPLETE then
      throw IllegalStateException(s"Shadow map framebuffer is incomplete (GL status $status)")
    (framebuffer, texture)
  end createShadowMap

end GlModelRenderer
