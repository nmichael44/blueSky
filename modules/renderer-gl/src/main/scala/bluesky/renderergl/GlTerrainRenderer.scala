package bluesky.renderergl

import bluesky.core.world.StaticMap
import bluesky.ui.{ Camera, TerrainHeight }
import java.nio.FloatBuffer
import org.lwjgl.opengl.GL46C.*
import org.lwjgl.system.MemoryUtil

/** OpenGL 4.6 Core renderer for the 3D heightfield terrain mesh, embedded cliff boulders, and GPU height texture.
  *
  * Renders both into the sun shadow map (so cliffs and rock formations cast real shadows across low ground) and into
  * the main color/depth buffer with linear PBR lighting, procedural surface splatting, and projected Fog of War.
  */
final class GlTerrainRenderer private (
  sceneProgram: Int,
  shadowProgram: Int,
  vao: Int,
  vertexBuffer: Int,
  indexBuffer: Int,
  indexCount: Int,
  val heightTexture: Int,
  val heightGridWidth: Int,
  val heightGridHeight: Int,
):
  import GlTerrainRenderer.*

  /** Renders terrain and cliff rock depth into the currently bound shadow framebuffer. */
  def renderShadows(lightMatrix: Array[Float]): Unit =
    glEnable(GL_DEPTH_TEST)
    glDepthFunc(GL_LESS)
    glDisable(GL_BLEND)
    glEnable(GL_POLYGON_OFFSET_FILL)
    glPolygonOffset(ShadowSlopeBias, ShadowConstantBias)
    glProgramUniformMatrix4fv(shadowProgram, ViewProjLoc, false, lightMatrix)
    glUseProgram(shadowProgram)
    glBindVertexArray(vao)
    glDrawElements(GL_TRIANGLES, indexCount, GL_UNSIGNED_INT, 0L)
    glBindVertexArray(0)
    glDisable(GL_POLYGON_OFFSET_FILL)
  end renderShadows

  /** Renders the lit, shadowed, and fog-projected 3D terrain mesh into the active framebuffer. */
  def renderScene(
    camera: Camera,
    worldMatrix: Array[Float],
    lightMatrix: Array[Float],
    fogTexture: Int,
    shadowTexture: Int,
    fogEnabled: Boolean,
    placingBuilding: Boolean,
    mapWidth: Int,
    mapHeight: Int,
  ): Unit =
    val (eyeX, eyeY, eyeZ) = camera.eye
    val gridStrength: Float = if placingBuilding then PlacingGridStrength else IdleGridStrength
    glEnable(GL_DEPTH_TEST)
    glDepthFunc(GL_LESS)
    glDepthMask(true)
    glDisable(GL_BLEND)
    glProgramUniform2f(sceneProgram, MapSizeLoc, mapWidth.toFloat, mapHeight.toFloat)
    glProgramUniformMatrix4fv(sceneProgram, ViewProjLoc, false, worldMatrix)
    glProgramUniformMatrix4fv(sceneProgram, LightMatrixLoc, false, lightMatrix)
    glProgramUniform3f(sceneProgram, EyeLoc, eyeX.toFloat, eyeY.toFloat, eyeZ.toFloat)
    glProgramUniform3f(sceneProgram, SunLoc, SunLight.DirectionX, SunLight.DirectionY, SunLight.DirectionZ)
    glProgramUniform1i(sceneProgram, FogEnabledLoc, if fogEnabled then 1 else 0)
    glProgramUniform1f(sceneProgram, GridStrengthLoc, gridStrength)
    glBindTextureUnit(FogTextureUnit, fogTexture)
    glBindTextureUnit(ShadowTextureUnit, shadowTexture)
    glUseProgram(sceneProgram)
    glBindVertexArray(vao)
    glDrawElements(GL_TRIANGLES, indexCount, GL_UNSIGNED_INT, 0L)
    glBindVertexArray(0)
  end renderScene

  def dispose(): Unit =
    glDeleteProgram(sceneProgram)
    glDeleteProgram(shadowProgram)
    glDeleteTextures(heightTexture)
    glDeleteVertexArrays(vao)
    glDeleteBuffers(vertexBuffer)
    glDeleteBuffers(indexBuffer)
  end dispose

end GlTerrainRenderer

object GlTerrainRenderer:
  private inline val MapSizeLoc = 0
  private inline val ViewProjLoc = 1
  private inline val LightMatrixLoc = 2
  private inline val EyeLoc = 4
  private inline val SunLoc = 5
  private inline val FogEnabledLoc = 6
  private inline val GridStrengthLoc = 7
  private inline val FogTextureUnit = 0
  private inline val ShadowTextureUnit = 1

  private inline val VertexBinding = 0
  private inline val FloatBytes = 4
  private inline val ShadowSlopeBias = 2.0f
  private inline val ShadowConstantBias = 4.0f
  private inline val IdleGridStrength = 0.0f
  private inline val PlacingGridStrength = 0.24f

  def create(map: StaticMap, terrainHeight: TerrainHeight): GlTerrainRenderer =
    val scene: Int = GlShaders.compileProgram(GlShaders.Terrain3dVert, GlShaders.Terrain3dFrag, "terrain3d")
    val shadow: Int =
      GlShaders.compileProgram(GlShaders.Terrain3dShadowVert, GlShaders.Terrain3dShadowFrag, "terrain3d shadow")

    val mesh: TerrainMesh = TerrainMesh.build(map, terrainHeight)

    val vertexBuffer: Int = glCreateBuffers()
    glNamedBufferStorage(vertexBuffer, mesh.vertices, 0)
    val indexBuffer: Int = glCreateBuffers()
    glNamedBufferStorage(indexBuffer, mesh.indices, 0)

    val vao: Int = glCreateVertexArrays()
    glVertexArrayElementBuffer(vao, indexBuffer)
    glVertexArrayVertexBuffer(vao, VertexBinding, vertexBuffer, 0L, TerrainMesh.BytesPerVertex)
    TerrainMesh.AttribSizes.indices.foreach: attrib =>
      val offset: Int = TerrainMesh.AttribSizes.take(attrib).sum * FloatBytes
      glEnableVertexArrayAttrib(vao, attrib)
      glVertexArrayAttribFormat(vao, attrib, TerrainMesh.AttribSizes(attrib), GL_FLOAT, false, offset)
      glVertexArrayAttribBinding(vao, attrib, VertexBinding)

    val heightTex: Int = createHeightTexture(terrainHeight)

    new GlTerrainRenderer(
      sceneProgram = scene,
      shadowProgram = shadow,
      vao = vao,
      vertexBuffer = vertexBuffer,
      indexBuffer = indexBuffer,
      indexCount = mesh.indices.length,
      heightTexture = heightTex,
      heightGridWidth = terrainHeight.gridWidth,
      heightGridHeight = terrainHeight.gridHeight,
    )
  end create

  private def createHeightTexture(terrainHeight: TerrainHeight): Int =
    val gw: Int = terrainHeight.gridWidth
    val gh: Int = terrainHeight.gridHeight
    val tex: Int = glCreateTextures(GL_TEXTURE_2D)
    glTextureParameteri(tex, GL_TEXTURE_MIN_FILTER, GL_LINEAR)
    glTextureParameteri(tex, GL_TEXTURE_MAG_FILTER, GL_LINEAR)
    glTextureParameteri(tex, GL_TEXTURE_WRAP_S, GL_CLAMP_TO_EDGE)
    glTextureParameteri(tex, GL_TEXTURE_WRAP_T, GL_CLAMP_TO_EDGE)
    glTextureStorage2D(tex, 1, GL_R32F, gw, gh)

    val raw: IArray[Float] = terrainHeight.rawVertexHeights
    val buf: FloatBuffer = MemoryUtil.memAllocFloat(raw.length)
    try
      var i: Int = 0
      while i < raw.length do
        buf.put(i, raw(i))
        i += 1
      glPixelStorei(GL_UNPACK_ALIGNMENT, 4)
      glTextureSubImage2D(tex, 0, 0, 0, gw, gh, GL_RED, GL_FLOAT, buf)
    finally MemoryUtil.memFree(buf)
    tex
  end createHeightTexture

end GlTerrainRenderer
