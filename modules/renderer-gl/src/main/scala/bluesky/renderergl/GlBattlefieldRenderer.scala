package bluesky.renderergl

import bluesky.core.world.{ StaticMap, VisionGrid }
import bluesky.ui.{ Camera, MinimapRect }
import java.nio.ByteBuffer
import org.lwjgl.opengl.GL46C.*
import org.lwjgl.system.MemoryUtil

/** OpenGL 4.6 Core GPU renderer drawing procedural terrain, batched SDF instances, and smooth Fog of War.
  *
  * Uses Direct State Access throughout: objects are created with `glCreate*` and edited by name
  * (`glNamedBufferStorage`, `glTextureSubImage2D`, `glVertexArray*`, `glProgramUniform*`), so correctness never
  * depends on what happens to be bound. Binds remain only where drawing requires them (program, VAO, texture unit).
  */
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
      glPixelStorei(GL_UNPACK_ALIGNMENT, 1)
      glTextureSubImage2D(fogTex, 0, 0, 0, mapWidth, mapHeight, GL_RED, GL_UNSIGNED_BYTE, fogBuffer)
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

    // Stream every batch of this frame into its ring region (waits only if the GPU is behind), then attach the
    // ring's current buffer: it changes when the ring grows, and re-attaching costs one call.
    frameBatches(WorldBatchIndex) = worldBatch
    frameBatches(OverlayBatchIndex) = overlayBatch
    frameBatches(MinimapBatchIndex) = minimapBatch
    instanceRing.uploadFrame(frameBatches)
    glVertexArrayVertexBuffer(quadVao, InstanceBinding, instanceRing.vbo, 0L, InstanceBatch.BytesPerInstance)

    glBindVertexArray(quadVao)

    // Pass 1: Procedural terrain with high-ground elevation shadows & ramps (1 quad)
    glDisable(GL_BLEND)
    drawMapQuad(terrainProgram, terrainTex, camX, camY, camScale, vw, vh)

    // Pass 2: Single-draw-call GPU-instanced SDF resources, buildings, units, bars, order lines & VFX
    glEnable(GL_BLEND)
    glBlendFunc(GL_SRC_ALPHA, GL_ONE_MINUS_SRC_ALPHA)
    drawInstancedBatch(worldBatch, WorldBatchIndex, camX, camY, camScale, vw, vh, screenSpace = 0)

    // Pass 3: Smooth multi-tap GPU Fog of War shader
    if fogEnabled then drawMapQuad(fogProgram, fogTex, camX, camY, camScale, vw, vh)

    // Pass 4: Screen-space overlays (drag selection box & minimap dark backing)
    drawInstancedBatch(overlayBatch, OverlayBatchIndex, camX, camY, camScale, vw, vh, screenSpace = 1)

    // Pass 5: GPU Minimap (reuses terrainTex + fogTex with minimap projection + instanced blips)
    val mmScale: Float = minimapRect.pxPerTile.toFloat
    val mmOriginX: Float = (-minimapRect.mapX / minimapRect.pxPerTile).toFloat
    val mmOriginY: Float = (-minimapRect.mapY / minimapRect.pxPerTile).toFloat

    glDisable(GL_BLEND)
    drawMapQuad(terrainProgram, terrainTex, mmOriginX, mmOriginY, mmScale, vw, vh)

    glEnable(GL_BLEND)
    glBlendFunc(GL_SRC_ALPHA, GL_ONE_MINUS_SRC_ALPHA)
    if fogEnabled then drawMapQuad(fogProgram, fogTex, mmOriginX, mmOriginY, mmScale, vw, vh)

    drawInstancedBatch(minimapBatch, MinimapBatchIndex, camX, camY, camScale, vw, vh, screenSpace = 1)

    glBindVertexArray(0)
    // Fence after the last draw reading this frame's region, so the ring knows when it may be rewritten.
    instanceRing.endFrame()
  end renderFrame

  /** Draws one map-sized quad (terrain or fog program) sampling `texture` with the given camera projection. */
  private def drawMapQuad(
    program: Int,
    texture: Int,
    camX: Float,
    camY: Float,
    camScale: Float,
    vw: Float,
    vh: Float,
  ): Unit =
    glProgramUniform2f(program, MapSizeLoc, mapWidth.toFloat, mapHeight.toFloat)
    glProgramUniform4f(program, CameraLoc, camX, camY, camScale, 0.0f)
    glProgramUniform2f(program, ViewportLoc, vw, vh)
    glBindTextureUnit(MapTextureUnit, texture)
    glUseProgram(program)
    glDrawElements(GL_TRIANGLES, QuadIndexCount, GL_UNSIGNED_INT, 0L)
  end drawMapQuad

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
      glProgramUniform4f(spriteProgram, CameraLoc, camX, camY, camScale, 0.0f)
      glProgramUniform2f(spriteProgram, ViewportLoc, vw, vh)
      glProgramUniform1i(spriteProgram, ScreenSpaceLoc, screenSpace)
      glUseProgram(spriteProgram)
      // `baseinstance` offsets only the per-instance (divisor 1) attributes: this batch's slice of the ring.
      val baseInstance: Int = instanceRing.baseInstanceOf(batchIndex)
      glDrawElementsInstancedBaseInstance(GL_TRIANGLES, QuadIndexCount, GL_UNSIGNED_INT, 0L, batch.count, baseInstance)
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
  // Vertex attribute locations (match `layout(location = N) in` in the shaders)
  private inline val CornerAttrib = 0
  private inline val RectAttrib = 1
  private inline val ColorAttrib = 2
  private inline val ParamsAttrib = 3
  // Vertex buffer binding points on the VAO: quad corners per vertex, instance data per instance
  private inline val QuadBinding = 0
  private inline val InstanceBinding = 1
  // Explicit uniform locations / sampler bindings (match `layout(location|binding = N) uniform` in the shaders)
  private inline val MapSizeLoc = 0
  private inline val CameraLoc = 1
  private inline val ViewportLoc = 2
  private inline val ScreenSpaceLoc = 3
  private inline val MapTextureUnit = 0

  private inline val CornerComponents = 2
  private inline val CornerStrideBytes = 8
  private inline val Vec4Components = 4
  private inline val Vec4Bytes = 16
  private inline val InitialInstancesPerFrame = 4096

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

    // Immutable static geometry: flags = 0 means "never written by the CPU again".
    val quadVbo: Int = glCreateBuffers()
    glNamedBufferStorage(quadVbo, QuadVertices, 0)
    val quadEbo: Int = glCreateBuffers()
    glNamedBufferStorage(quadEbo, QuadIndices, 0)

    val instanceRing: InstanceRingBuffer = InstanceRingBuffer.create(InitialInstancesPerFrame)

    // The VAO describes the vertex format once; buffers are attached to binding points by name.
    val vao: Int = glCreateVertexArrays()
    glVertexArrayElementBuffer(vao, quadEbo)

    glVertexArrayVertexBuffer(vao, QuadBinding, quadVbo, 0L, CornerStrideBytes)
    glEnableVertexArrayAttrib(vao, CornerAttrib)
    glVertexArrayAttribFormat(vao, CornerAttrib, CornerComponents, GL_FLOAT, false, 0)
    glVertexArrayAttribBinding(vao, CornerAttrib, QuadBinding)

    glVertexArrayVertexBuffer(vao, InstanceBinding, instanceRing.vbo, 0L, InstanceBatch.BytesPerInstance)
    glVertexArrayBindingDivisor(vao, InstanceBinding, 1) // advance once per instance, not per vertex
    defineInstanceAttrib(vao, RectAttrib, 0)
    defineInstanceAttrib(vao, ColorAttrib, 1)
    defineInstanceAttrib(vao, ParamsAttrib, 2)

    val terrainTex: Int = createMapTexture(map, GL_RGBA8, GL_NEAREST)
    val terrainBuf: ByteBuffer = MemoryUtil.memAlloc(map.width * map.height * TerrainData.ChannelsPerTile)
    try
      TerrainData.writeIntoBuffer(map, terrainBuf)
      glPixelStorei(GL_UNPACK_ALIGNMENT, 1)
      glTextureSubImage2D(terrainTex, 0, 0, 0, map.width, map.height, GL_RGBA, GL_UNSIGNED_BYTE, terrainBuf)
    finally MemoryUtil.memFree(terrainBuf)

    // GL_LINEAR for smooth fog edges; cleared to 0 (Unexplored) on the GPU, no zeroed CPU buffer needed.
    val fogTex: Int = createMapTexture(map, GL_R8, GL_LINEAR)
    glClearTexImage(fogTex, 0, GL_RED, GL_UNSIGNED_BYTE, null: ByteBuffer | Null)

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
    )
  end create

  /** Declares per-instance `vec4` attribute `attrib` as the `vec4Index`-th vec4 of each 48-byte instance record. */
  private def defineInstanceAttrib(vao: Int, attrib: Int, vec4Index: Int): Unit =
    glEnableVertexArrayAttrib(vao, attrib)
    glVertexArrayAttribFormat(vao, attrib, Vec4Components, GL_FLOAT, false, vec4Index * Vec4Bytes)
    glVertexArrayAttribBinding(vao, attrib, InstanceBinding)
  end defineInstanceAttrib

  /** Creates an immutable 1-texel-per-tile map texture with the given internal format and filter. */
  private def createMapTexture(map: StaticMap, internalFormat: Int, filter: Int): Int =
    val tex: Int = glCreateTextures(GL_TEXTURE_2D)
    glTextureParameteri(tex, GL_TEXTURE_MIN_FILTER, filter)
    glTextureParameteri(tex, GL_TEXTURE_MAG_FILTER, filter)
    glTextureParameteri(tex, GL_TEXTURE_WRAP_S, GL_CLAMP_TO_EDGE)
    glTextureParameteri(tex, GL_TEXTURE_WRAP_T, GL_CLAMP_TO_EDGE)
    glTextureStorage2D(tex, 1, internalFormat, map.width, map.height)
    tex
  end createMapTexture

end GlBattlefieldRenderer
