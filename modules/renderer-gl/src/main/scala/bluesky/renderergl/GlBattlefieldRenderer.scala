package bluesky.renderergl

import bluesky.core.world.{ StaticMap, VisionGrid }
import bluesky.ui.{ Camera, MinimapRect }
import java.nio.ByteBuffer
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
  instanceRing: InstanceRingBuffer,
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
  import GlBattlefieldRenderer.*

  private inline val UninitializedTick = -1L
  private inline val QuadIndexCount = 6
  private inline val WorldBatchIndex = 0
  private inline val OverlayBatchIndex = 1
  private inline val MinimapBatchIndex = 2
  private inline val BatchesPerFrame = 3

  private val fogScratch: Array[Byte] = new Array[Byte](mapWidth * mapHeight)
  private val fogBuffer: ByteBuffer = MemoryUtil.memAlloc(mapWidth * mapHeight)
  private val frameBatches: Array[InstanceBatch] = new Array[InstanceBatch](BatchesPerFrame)
  private var lastFogTick: Long = UninitializedTick

  /** Frames where the CPU had to wait for the GPU before streaming instances (see `InstanceRingBuffer`). */
  def gpuStallCount: Long = instanceRing.stallCount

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

    // Stream every batch of this frame into its own ring region with a single map (waits only if the GPU is behind).
    frameBatches(WorldBatchIndex) = worldBatch
    frameBatches(OverlayBatchIndex) = overlayBatch
    frameBatches(MinimapBatchIndex) = minimapBatch
    instanceRing.uploadFrame(frameBatches)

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
    drawInstancedBatch(worldBatch, WorldBatchIndex, camX, camY, camScale, vw, vh, screenSpace = 0)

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
    drawInstancedBatch(overlayBatch, OverlayBatchIndex, camX, camY, camScale, vw, vh, screenSpace = 1)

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

    drawInstancedBatch(minimapBatch, MinimapBatchIndex, camX, camY, camScale, vw, vh, screenSpace = 1)

    glBindVertexArray(0)
    // Fence after the last draw reading this frame's region, so the ring knows when it may be rewritten.
    instanceRing.endFrame()
  end renderFrame

  private def drawInstancedBatch(
    batch: InstanceBatch,
    batchIndex: Int,
    camX: Float,
    camY: Float,
    camScale: Float,
    vw: Float,
    vh: Float,
    screenSpace: Int,
  ): Unit =
    if batch.count > 0 then
      // GL 3.3 has no base-instance draw, so point the per-instance attributes at this batch's slice of the ring.
      glBindBuffer(GL_ARRAY_BUFFER, instanceRing.vbo)
      bindInstanceAttributes(instanceRing.offsetOf(batchIndex))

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
    instanceRing.dispose()
    glDeleteBuffers(quadEbo)
    glDeleteBuffers(quadVbo)
    glDeleteVertexArrays(quadVao)
    MemoryUtil.memFree(fogBuffer)
  end dispose

end GlBattlefieldRenderer

object GlBattlefieldRenderer:
  private inline val RectAttrib = 1
  private inline val ColorAttrib = 2
  private inline val ParamsAttrib = 3
  private inline val Vec4Components = 4
  private inline val Vec4Bytes = 16
  private inline val InitialInstancesPerFrame = 4096

  /** Points the three per-instance `vec4` attributes (aRect, aColor, aParams) at `byteOffset` in the bound buffer. */
  private def bindInstanceAttributes(byteOffset: Long): Unit =
    val stride: Int = InstanceBatch.BytesPerInstance
    glVertexAttribPointer(RectAttrib, Vec4Components, GL_FLOAT, false, stride, byteOffset + 0L * Vec4Bytes)
    glVertexAttribPointer(ColorAttrib, Vec4Components, GL_FLOAT, false, stride, byteOffset + 1L * Vec4Bytes)
    glVertexAttribPointer(ParamsAttrib, Vec4Components, GL_FLOAT, false, stride, byteOffset + 2L * Vec4Bytes)
  end bindInstanceAttributes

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

    // Per-instance attributes advance once per instance (divisor 1); offsets are re-pointed per batch at draw time.
    val instanceRing: InstanceRingBuffer = InstanceRingBuffer.create(InitialInstancesPerFrame)
    bindInstanceAttributes(0L)
    glEnableVertexAttribArray(RectAttrib)
    glVertexAttribDivisor(RectAttrib, 1)
    glEnableVertexAttribArray(ColorAttrib)
    glVertexAttribDivisor(ColorAttrib, 1)
    glEnableVertexAttribArray(ParamsAttrib)
    glVertexAttribDivisor(ParamsAttrib, 1)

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
      instanceRing = instanceRing,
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
