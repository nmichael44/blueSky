package bluesky.renderergl

import bluesky.core.world.{ StaticMap, VisionGrid }
import bluesky.ui.{ Camera, MinimapRect }
import java.nio.{ ByteBuffer, FloatBuffer }
import org.lwjgl.opengl.GL33C.*
import org.lwjgl.system.MemoryUtil

/** OpenGL 3.3 Core GPU renderer drawing procedural terrain, batched SDF instances, and smooth Fog of War. */
final class GlBattlefieldRenderer private (
  mapWidth: Int,
  mapHeight: Int,
  terrainProgram: Int,
  spriteProgram: Int,
  fogProgram: Int,
  quadVao: Int,
  quadVbo: Int,
  quadEbo: Int,
  instanceVbo: Int,
  terrainTex: Int,
  fogTex: Int,
  terrainMapSizeLoc: Int,
  terrainCameraLoc: Int,
  terrainViewportLoc: Int,
  terrainTexLoc: Int,
  spriteCameraLoc: Int,
  spriteViewportLoc: Int,
  spriteScreenSpaceLoc: Int,
  fogMapSizeLoc: Int,
  fogCameraLoc: Int,
  fogViewportLoc: Int,
  fogTexLoc: Int,
):
  private inline val UninitializedTick = -1L
  private inline val QuadIndexCount = 6

  private val fogScratch: Array[Byte] = new Array[Byte](mapWidth * mapHeight)
  private val fogBuffer: ByteBuffer = MemoryUtil.memAlloc(mapWidth * mapHeight)
  private var instanceFloatBuf: FloatBuffer =
    MemoryUtil.memAllocFloat(InstanceBatch.DefaultInitialCapacity * InstanceBatch.FloatsPerInstance)
  private var instanceGpuCapacityFloats: Int =
    InstanceBatch.DefaultInitialCapacity * InstanceBatch.FloatsPerInstance
  private var lastFogTick: Long = UninitializedTick

  /** Uploads `VisionGrid` bytes into the `R8` GPU Fog texture only when `tick` advances (20 Hz). */
  def updateFogIfNeeded(tick: Long, vision: VisionGrid): Unit =
    if tick != lastFogTick then
      FogTextureData.writeIntoBuffer(vision, fogScratch, fogBuffer)
      glBindTexture(GL_TEXTURE_2D, fogTex)
      glPixelStorei(GL_UNPACK_ALIGNMENT, 1)
      glTexSubImage2D(GL_TEXTURE_2D, 0, 0, 0, mapWidth, mapHeight, GL_RED, GL_UNSIGNED_BYTE, fogBuffer)
      lastFogTick = tick
  end updateFogIfNeeded

  /** Renders terrain, world-space instanced battlefield sprites, smooth Fog of War, overlays, and GPU minimap. */
  def renderFrame(
    fbWidth: Int,
    fbHeight: Int,
    viewportWidth: Double,
    viewportHeight: Double,
    camera: Camera,
    worldBatch: InstanceBatch,
    overlayBatch: InstanceBatch,
    minimapRect: MinimapRect,
    minimapBatch: InstanceBatch,
    fogEnabled: Boolean,
  ): Unit =
    // Reset GL state modified by NanoVG on the previous frame
    glDisable(GL_STENCIL_TEST)
    glDisable(GL_CULL_FACE)
    glDisable(GL_DEPTH_TEST)

    glViewport(0, 0, fbWidth, fbHeight)
    glClearColor(0.04f, 0.05f, 0.07f, 1.0f)
    glClear(GL_COLOR_BUFFER_BIT | GL_STENCIL_BUFFER_BIT)

    val vw: Float = viewportWidth.toFloat
    val vh: Float = viewportHeight.toFloat
    val camX: Float = camera.originX.toFloat
    val camY: Float = camera.originY.toFloat
    val camScale: Float = camera.pixelsPerTile.toFloat

    glBindVertexArray(quadVao)

    // Pass 1: Procedural terrain with high-ground elevation shadows & ramps (1 quad)
    glDisable(GL_BLEND)
    glUseProgram(terrainProgram)
    glUniform2f(terrainMapSizeLoc, mapWidth.toFloat, mapHeight.toFloat)
    glUniform4f(terrainCameraLoc, camX, camY, camScale, 0.0f)
    glUniform2f(terrainViewportLoc, vw, vh)
    glActiveTexture(GL_TEXTURE0)
    glBindTexture(GL_TEXTURE_2D, terrainTex)
    glUniform1i(terrainTexLoc, 0)
    glDrawElements(GL_TRIANGLES, QuadIndexCount, GL_UNSIGNED_INT, 0L)

    // Pass 2: Single-draw-call GPU-instanced SDF resources, buildings, units, bars, order lines & VFX
    glEnable(GL_BLEND)
    glBlendFunc(GL_SRC_ALPHA, GL_ONE_MINUS_SRC_ALPHA)
    drawInstancedBatch(worldBatch, camX, camY, camScale, vw, vh, screenSpace = 0)

    // Pass 3: Smooth multi-tap GPU Fog of War shader
    if fogEnabled then
      glUseProgram(fogProgram)
      glUniform2f(fogMapSizeLoc, mapWidth.toFloat, mapHeight.toFloat)
      glUniform4f(fogCameraLoc, camX, camY, camScale, 0.0f)
      glUniform2f(fogViewportLoc, vw, vh)
      glActiveTexture(GL_TEXTURE0)
      glBindTexture(GL_TEXTURE_2D, fogTex)
      glUniform1i(fogTexLoc, 0)
      glDrawElements(GL_TRIANGLES, QuadIndexCount, GL_UNSIGNED_INT, 0L)

    // Pass 4: Screen-space overlays (drag selection box & minimap dark backing)
    if overlayBatch.count > 0 then
      drawInstancedBatch(overlayBatch, camX, camY, camScale, vw, vh, screenSpace = 1)

    // Pass 5: GPU Minimap (reuses terrainTex + fogTex with minimap projection + instanced blips)
    val mmScale: Float = minimapRect.pxPerTile.toFloat
    val mmOriginX: Float = (-minimapRect.mapX / minimapRect.pxPerTile).toFloat
    val mmOriginY: Float = (-minimapRect.mapY / minimapRect.pxPerTile).toFloat

    glDisable(GL_BLEND)
    glUseProgram(terrainProgram)
    glUniform2f(terrainMapSizeLoc, mapWidth.toFloat, mapHeight.toFloat)
    glUniform4f(terrainCameraLoc, mmOriginX, mmOriginY, mmScale, 0.0f)
    glUniform2f(terrainViewportLoc, vw, vh)
    glActiveTexture(GL_TEXTURE0)
    glBindTexture(GL_TEXTURE_2D, terrainTex)
    glUniform1i(terrainTexLoc, 0)
    glDrawElements(GL_TRIANGLES, QuadIndexCount, GL_UNSIGNED_INT, 0L)

    glEnable(GL_BLEND)
    glBlendFunc(GL_SRC_ALPHA, GL_ONE_MINUS_SRC_ALPHA)
    if fogEnabled then
      glUseProgram(fogProgram)
      glUniform2f(fogMapSizeLoc, mapWidth.toFloat, mapHeight.toFloat)
      glUniform4f(fogCameraLoc, mmOriginX, mmOriginY, mmScale, 0.0f)
      glUniform2f(fogViewportLoc, vw, vh)
      glActiveTexture(GL_TEXTURE0)
      glBindTexture(GL_TEXTURE_2D, fogTex)
      glUniform1i(fogTexLoc, 0)
      glDrawElements(GL_TRIANGLES, QuadIndexCount, GL_UNSIGNED_INT, 0L)

    if minimapBatch.count > 0 then
      drawInstancedBatch(minimapBatch, camX, camY, camScale, vw, vh, screenSpace = 1)

    glBindVertexArray(0)
  end renderFrame

  private def drawInstancedBatch(
    batch: InstanceBatch,
    camX: Float,
    camY: Float,
    camScale: Float,
    vw: Float,
    vh: Float,
    screenSpace: Int,
  ): Unit =
    if batch.count > 0 then
      val neededFloats: Int = batch.floatCount
      if neededFloats > instanceFloatBuf.capacity() then
        val newCap: Int = math.max(neededFloats, instanceFloatBuf.capacity() * 2)
        MemoryUtil.memFree(instanceFloatBuf)
        instanceFloatBuf = MemoryUtil.memAllocFloat(newCap)

      batch.copyTo(instanceFloatBuf)
      glBindBuffer(GL_ARRAY_BUFFER, instanceVbo)
      if neededFloats > instanceGpuCapacityFloats then
        instanceGpuCapacityFloats = instanceFloatBuf.capacity()
        glBufferData(GL_ARRAY_BUFFER, instanceGpuCapacityFloats.toLong * 4L, GL_STREAM_DRAW)
      glBufferSubData(GL_ARRAY_BUFFER, 0L, instanceFloatBuf)

      glUseProgram(spriteProgram)
      glUniform4f(spriteCameraLoc, camX, camY, camScale, 0.0f)
      glUniform2f(spriteViewportLoc, vw, vh)
      glUniform1i(spriteScreenSpaceLoc, screenSpace)
      glDrawElementsInstanced(GL_TRIANGLES, QuadIndexCount, GL_UNSIGNED_INT, 0L, batch.count)
  end drawInstancedBatch

  /** Releases all OpenGL objects and off-heap LWJGL memory buffers. */
  def dispose(): Unit =
    glDeleteProgram(terrainProgram)
    glDeleteProgram(spriteProgram)
    glDeleteProgram(fogProgram)
    glDeleteTextures(terrainTex)
    glDeleteTextures(fogTex)
    glDeleteBuffers(instanceVbo)
    glDeleteBuffers(quadEbo)
    glDeleteBuffers(quadVbo)
    glDeleteVertexArrays(quadVao)
    MemoryUtil.memFree(fogBuffer)
    MemoryUtil.memFree(instanceFloatBuf)
  end dispose

end GlBattlefieldRenderer

object GlBattlefieldRenderer:
  private val QuadVertices: Array[Float] = Array(
    -1.0f, -1.0f,
    1.0f, -1.0f,
    1.0f, 1.0f,
    -1.0f, 1.0f,
  )
  private val QuadIndices: Array[Int] = Array(0, 1, 2, 0, 2, 3)

  def create(map: StaticMap): GlBattlefieldRenderer =
    val terrainProg: Int = GlShaders.compileProgram(GlShaders.TerrainVert, GlShaders.TerrainFrag, "terrain")
    val spriteProg: Int = GlShaders.compileProgram(GlShaders.SpriteVert, GlShaders.SpriteFrag, "sprite")
    val fogProg: Int = GlShaders.compileProgram(GlShaders.FogVert, GlShaders.FogFrag, "fog")

    val vao: Int = glGenVertexArrays()
    glBindVertexArray(vao)

    val quadVbo: Int = glGenBuffers()
    glBindBuffer(GL_ARRAY_BUFFER, quadVbo)
    glBufferData(GL_ARRAY_BUFFER, QuadVertices, GL_STATIC_DRAW)
    glEnableVertexAttribArray(0)
    glVertexAttribPointer(0, 2, GL_FLOAT, false, 8, 0L)

    val quadEbo: Int = glGenBuffers()
    glBindBuffer(GL_ELEMENT_ARRAY_BUFFER, quadEbo)
    glBufferData(GL_ELEMENT_ARRAY_BUFFER, QuadIndices, GL_STATIC_DRAW)

    val instanceVbo: Int = glGenBuffers()
    glBindBuffer(GL_ARRAY_BUFFER, instanceVbo)
    val initialBytes: Long = InstanceBatch.DefaultInitialCapacity.toLong * InstanceBatch.BytesPerInstance.toLong
    glBufferData(GL_ARRAY_BUFFER, initialBytes, GL_STREAM_DRAW)

    val stride: Int = InstanceBatch.BytesPerInstance
    glEnableVertexAttribArray(1)
    glVertexAttribPointer(1, 4, GL_FLOAT, false, stride, 0L)
    glVertexAttribDivisor(1, 1)

    glEnableVertexAttribArray(2)
    glVertexAttribPointer(2, 4, GL_FLOAT, false, stride, 16L)
    glVertexAttribDivisor(2, 1)

    glEnableVertexAttribArray(3)
    glVertexAttribPointer(3, 4, GL_FLOAT, false, stride, 32L)
    glVertexAttribDivisor(3, 1)

    glBindVertexArray(0)

    // Static RGBA8 terrain texture (GL_NEAREST exact tile lookup)
    val terrainTex: Int = glGenTextures()
    glBindTexture(GL_TEXTURE_2D, terrainTex)
    glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MIN_FILTER, GL_NEAREST)
    glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MAG_FILTER, GL_NEAREST)
    glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_WRAP_S, GL_CLAMP_TO_EDGE)
    glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_WRAP_T, GL_CLAMP_TO_EDGE)
    val terrainBuf: ByteBuffer = MemoryUtil.memAlloc(map.width * map.height * TerrainData.ChannelsPerTile)
    try
      TerrainData.writeIntoBuffer(map, terrainBuf)
      glPixelStorei(GL_UNPACK_ALIGNMENT, 1)
      glTexImage2D(GL_TEXTURE_2D, 0, GL_RGBA8, map.width, map.height, 0, GL_RGBA, GL_UNSIGNED_BYTE, terrainBuf)
    finally MemoryUtil.memFree(terrainBuf)

    // Dynamic R8 Fog of War texture (GL_LINEAR for smooth GPU transitions)
    val fogTex: Int = glGenTextures()
    glBindTexture(GL_TEXTURE_2D, fogTex)
    glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MIN_FILTER, GL_LINEAR)
    glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MAG_FILTER, GL_LINEAR)
    glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_WRAP_S, GL_CLAMP_TO_EDGE)
    glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_WRAP_T, GL_CLAMP_TO_EDGE)
    val zeroFog: ByteBuffer = MemoryUtil.memCalloc(map.width * map.height)
    try
      glPixelStorei(GL_UNPACK_ALIGNMENT, 1)
      glTexImage2D(GL_TEXTURE_2D, 0, GL_R8, map.width, map.height, 0, GL_RED, GL_UNSIGNED_BYTE, zeroFog)
    finally MemoryUtil.memFree(zeroFog)

    new GlBattlefieldRenderer(
      mapWidth = map.width,
      mapHeight = map.height,
      terrainProgram = terrainProg,
      spriteProgram = spriteProg,
      fogProgram = fogProg,
      quadVao = vao,
      quadVbo = quadVbo,
      quadEbo = quadEbo,
      instanceVbo = instanceVbo,
      terrainTex = terrainTex,
      fogTex = fogTex,
      terrainMapSizeLoc = glGetUniformLocation(terrainProg, "uMapSize"),
      terrainCameraLoc = glGetUniformLocation(terrainProg, "uCamera"),
      terrainViewportLoc = glGetUniformLocation(terrainProg, "uViewport"),
      terrainTexLoc = glGetUniformLocation(terrainProg, "uTerrainTex"),
      spriteCameraLoc = glGetUniformLocation(spriteProg, "uCamera"),
      spriteViewportLoc = glGetUniformLocation(spriteProg, "uViewport"),
      spriteScreenSpaceLoc = glGetUniformLocation(spriteProg, "uScreenSpace"),
      fogMapSizeLoc = glGetUniformLocation(fogProg, "uMapSize"),
      fogCameraLoc = glGetUniformLocation(fogProg, "uCamera"),
      fogViewportLoc = glGetUniformLocation(fogProg, "uViewport"),
      fogTexLoc = glGetUniformLocation(fogProg, "uFogTex"),
    )
  end create

end GlBattlefieldRenderer
