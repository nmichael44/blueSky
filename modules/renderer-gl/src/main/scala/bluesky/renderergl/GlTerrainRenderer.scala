package bluesky.renderergl

import bluesky.core.scenario.{ MapLandmark, MapTheme }
import bluesky.core.world.StaticMap
import bluesky.ui.{ Camera, TerrainHeight }
import java.nio.FloatBuffer
import org.lwjgl.opengl.GL46C.*
import org.lwjgl.system.MemoryUtil

/** OpenGL 4.6 Core renderer for the 3D heightfield terrain mesh, cliff props, animated water/lava, and height texture.
  *
  * Renders both into the sun shadow map (so cliffs, spires, and 3D forest trees cast real shadows across low ground and
  * water) and into the main color/depth buffer with linear PBR lighting, theme biome splatting, and projected FoW.
  */
final class GlTerrainRenderer private (
  sceneProgram: Int,
  shadowProgram: Int,
  waterProgram: Int,
  vao: Int,
  vertexBuffer: Int,
  indexBuffer: Int,
  indexCount: Int,
  val hasWater: Boolean,
  val theme: MapTheme,
  val heightTexture: Int,
  val heightGridWidth: Int,
  val heightGridHeight: Int,
):
  import GlTerrainRenderer.*

  /** Renders terrain, cliff boulders, spires, and 3D trees into the currently bound shadow framebuffer. */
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
    glProgramUniform1i(sceneProgram, ThemeLoc, theme.tag)
    glBindTextureUnit(FogTextureUnit, fogTexture)
    glBindTextureUnit(ShadowTextureUnit, shadowTexture)
    glUseProgram(sceneProgram)
    glBindVertexArray(vao)
    glDrawElements(GL_TRIANGLES, indexCount, GL_UNSIGNED_INT, 0L)
    glBindVertexArray(0)
  end renderScene

  /** Renders animated translucent turquoise water, glacial fjords, or molten lava over the terrain bed. */
  def renderWater(
    quadVao: Int,
    camera: Camera,
    worldMatrix: Array[Float],
    lightMatrix: Array[Float],
    fogTexture: Int,
    shadowTexture: Int,
    fogEnabled: Boolean,
    timeSeconds: Float,
    mapWidth: Int,
    mapHeight: Int,
  ): Unit =
    if hasWater then
      val (eyeX, eyeY, eyeZ) = camera.eye
      glEnable(GL_DEPTH_TEST)
      glDepthFunc(GL_LESS)
      glDepthMask(false)
      glEnable(GL_BLEND)
      glBlendFunc(GL_SRC_ALPHA, GL_ONE_MINUS_SRC_ALPHA)
      glProgramUniform2f(waterProgram, MapSizeLoc, mapWidth.toFloat, mapHeight.toFloat)
      glProgramUniformMatrix4fv(waterProgram, ViewProjLoc, false, worldMatrix)
      glProgramUniformMatrix4fv(waterProgram, LightMatrixLoc, false, lightMatrix)
      glProgramUniform1f(waterProgram, WaterLevelLoc, TerrainHeight.WaterLevel.toFloat)
      glProgramUniform3f(waterProgram, EyeLoc, eyeX.toFloat, eyeY.toFloat, eyeZ.toFloat)
      glProgramUniform3f(waterProgram, SunLoc, SunLight.DirectionX, SunLight.DirectionY, SunLight.DirectionZ)
      glProgramUniform1i(waterProgram, FogEnabledLoc, if fogEnabled then 1 else 0)
      glProgramUniform1f(waterProgram, TimeLoc, timeSeconds)
      glProgramUniform1i(waterProgram, ThemeLoc, theme.tag)
      glProgramUniform2f(waterProgram, WaterHeightGridSizeLoc, heightGridWidth.toFloat, heightGridHeight.toFloat)
      glBindTextureUnit(FogTextureUnit, fogTexture)
      glBindTextureUnit(ShadowTextureUnit, shadowTexture)
      glBindTextureUnit(HeightTextureUnit, heightTexture)
      glUseProgram(waterProgram)
      glBindVertexArray(quadVao)
      glDrawElements(GL_TRIANGLES, QuadIndexCount, GL_UNSIGNED_INT, 0L)
      glBindVertexArray(0)
      glDepthMask(true)
  end renderWater

  def dispose(): Unit =
    glDeleteProgram(sceneProgram)
    glDeleteProgram(shadowProgram)
    glDeleteProgram(waterProgram)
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
  private inline val WaterLevelLoc = 3
  private inline val EyeLoc = 4
  private inline val SunLoc = 5
  private inline val FogEnabledLoc = 6
  private inline val GridStrengthLoc = 7
  private inline val TimeLoc = 7
  private inline val ThemeLoc = 8
  private inline val WaterHeightGridSizeLoc = 9
  private inline val FogTextureUnit = 0
  private inline val ShadowTextureUnit = 1
  private inline val HeightTextureUnit = 2

  private inline val QuadIndexCount = 6
  private inline val VertexBinding = 0
  private inline val FloatBytes = 4
  private inline val ShadowSlopeBias = 2.0f
  private inline val ShadowConstantBias = 4.0f
  private inline val IdleGridStrength = 0.0f
  private inline val PlacingGridStrength = 0.24f

  def create(
    map: StaticMap,
    terrainHeight: TerrainHeight,
    theme: MapTheme = MapTheme.FrontierCanyon,
    mainBasePositions: Vector[(Double, Double)] = Vector.empty,
    landmarks: Vector[MapLandmark] = Vector.empty,
  ): GlTerrainRenderer =
    val scene: Int = GlShaders.compileProgram(GlShaders.Terrain3dVert, GlShaders.Terrain3dFrag, "terrain3d")
    val shadow: Int =
      GlShaders.compileProgram(GlShaders.Terrain3dShadowVert, GlShaders.Terrain3dShadowFrag, "terrain3d shadow")
    val water: Int = GlShaders.compileProgram(GlShaders.WaterVert, GlShaders.WaterFrag, "water")

    val mesh: TerrainMesh = TerrainMesh.build(map, terrainHeight, theme, mainBasePositions, landmarks)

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
      waterProgram = water,
      vao = vao,
      vertexBuffer = vertexBuffer,
      indexBuffer = indexBuffer,
      indexCount = mesh.indices.length,
      hasWater = map.hasWater,
      theme = theme,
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
