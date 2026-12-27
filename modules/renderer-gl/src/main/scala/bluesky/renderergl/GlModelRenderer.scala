package bluesky.renderergl

import bluesky.core.scenario.MapTheme
import bluesky.ui.Camera
import org.lwjgl.opengl.GL46C.*

/** Draws all 3D models with one instanced call per model, once into the shadow map and once into the scene.
  *
  * Every model lives in shared `GlModelBuffers`. Instance data comes from the caller's `InstanceRingBuffer`.
  */
final class GlModelRenderer private (
  sceneProgram: Int,
  shadowProgram: Int,
  buffers: GlModelBuffers,
  shadowFramebuffer: Int,
  val shadowTexture: Int,
  theme: MapTheme,
):
  import GlModelRenderer.*

  /** Attaches this frame's instance buffer; must run before the two draw passes. */
  def attachInstances(instanceVbo: Int): Unit = buffers.attachInstances(instanceVbo)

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
    buffers.drawAll(shadowProgram, ShapeLoc, models.batchFor, baseInstanceOf)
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
    glProgramUniform1i(sceneProgram, ThemeLoc, theme.tag)
    glBindTextureUnit(FogTextureUnit, fogTexture)
    glBindTextureUnit(ShadowTextureUnit, shadowTexture)
    buffers.drawAll(sceneProgram, ShapeLoc, models.batchFor, baseInstanceOf)
  end renderScene

  def dispose(): Unit =
    glDeleteProgram(sceneProgram)
    glDeleteProgram(shadowProgram)
    glDeleteFramebuffers(shadowFramebuffer)
    glDeleteTextures(shadowTexture)
    buffers.dispose()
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
  private inline val ThemeLoc = 8
  private inline val FogTextureUnit = 0
  private inline val ShadowTextureUnit = 1

  private inline val ShadowSlopeBias = 1.5f
  private inline val ShadowConstantBias = 3.0f

  def create(meshes: Vector[ModelMesh], theme: MapTheme): GlModelRenderer =
    val scene: Int = GlShaders.compileProgram(GlShaders.ModelVert, GlShaders.ModelFrag, "model")
    val shadow: Int = GlShaders.compileProgram(GlShaders.ModelVert, GlShaders.ModelShadowFrag, "model shadow")

    val (framebuffer, texture) = createShadowMap()
    new GlModelRenderer(scene, shadow, GlModelBuffers.create(meshes), framebuffer, texture, theme)
  end create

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
