package bluesky.renderergl

import bluesky.core.scenario.{ MapLandmark, MapTheme }
import bluesky.core.world.{ StaticMap, VisionGrid }
import bluesky.ui.{ Camera, MinimapRect, TerrainHeight, Viewport }
import java.nio.ByteBuffer
import org.lwjgl.opengl.GL46C.*
import org.lwjgl.system.MemoryUtil

/** OpenGL 4.6 Core GPU renderer drawing 3D heightfield terrain, 3D models with sun shadows, SDF overlays, and FoW.
  *
  * Uses Direct State Access throughout: objects are created with `glCreate*` and edited by name
  * (`glNamedBufferStorage`, `glTextureSubImage2D`, `glVertexArray*`, `glProgramUniform*`), so correctness never
  * depends on what happens to be bound. Binds remain only where drawing requires them (program, VAO, texture unit).
  */
final class GlBattlefieldRenderer private (
  mapWidth: Int,
  mapHeight: Int,
  terrainHeight: TerrainHeight,
  terrainRenderer: GlTerrainRenderer,
  terrainProgram: Int,
  groundSpriteProgram: Int,
  spriteProgram: Int,
  fogProgram: Int,
  quadVao: Int,
  quadVbo: Int,
  quadEbo: Int,
  groundVao: Int,
  groundGridVbo: Int,
  groundGridEbo: Int,
  instanceRing: InstanceRingBuffer,
  terrainTex: Int,
  fogTex: Int,
  modelRenderer: GlModelRenderer,
  doodadRenderer: GlDoodadRenderer,
):
  import GlBattlefieldRenderer.*

  private inline val UninitializedTick = -1L
  private inline val QuadIndexCount = 6
  private inline val GroundBatchIndex = 0
  private inline val OverlayBatchIndex = 1
  private inline val MinimapBatchIndex = 2
  private inline val FirstModelBatchIndex = 3
  private inline val FirstDoodadBatchIndex = FirstModelBatchIndex + ModelLibrary.Count
  private inline val BatchesPerFrame = FirstDoodadBatchIndex + DoodadLibrary.Count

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

  /** Renders shadows, 3D terrain, animated water/lava, ground markings, 3D models, overlays and the minimap. */
  def renderFrame(
    fbWidth: Int,
    fbHeight: Int,
    camera: Camera,
    groundBatch: InstanceBatch,
    models: ModelBatches,
    overlayBatch: InstanceBatch,
    minimapRect: MinimapRect,
    minimapBatch: InstanceBatch,
    fogEnabled: Boolean,
    placingBuilding: Boolean = false,
    timeSeconds: Float = 0.0f,
  ): Unit =
    // Reset GL state modified by NanoVG or left by the previous frame
    glDisable(GL_STENCIL_TEST)
    glDisable(GL_CULL_FACE)
    glDisable(GL_DEPTH_TEST)
    glDepthMask(true)

    val worldMatrix: Array[Float] = camera.viewProjection
    val visibleArea: MapArea = MapArea.around(camera)
    val lightMatrix: Array[Float] = SunLight.viewProjection(camera.groundFootprint, terrainHeight.maxHeight)
    val screenMatrix: Array[Float] = flatProjection(0.0, 0.0, 1.0, camera.viewport)
    val minimapMatrix: Array[Float] =
      flatProjection(minimapRect.mapX, minimapRect.mapY, minimapRect.pxPerTile, camera.viewport)

    // Stream every batch of this frame into its ring region (waits only if the GPU is behind), then attach the
    // ring's current buffer: it changes when the ring grows, and re-attaching costs one call.
    frameBatches(GroundBatchIndex) = groundBatch
    frameBatches(OverlayBatchIndex) = overlayBatch
    frameBatches(MinimapBatchIndex) = minimapBatch
    var model: Int = 0
    while model < ModelLibrary.Count do
      frameBatches(FirstModelBatchIndex + model) = models.batchFor(model)
      model += 1
    doodadRenderer.collectVisible(visibleArea)
    var doodad: Int = 0
    while doodad < DoodadLibrary.Count do
      frameBatches(FirstDoodadBatchIndex + doodad) = doodadRenderer.batchFor(doodad)
      doodad += 1
    instanceRing.uploadFrame(frameBatches)
    glVertexArrayVertexBuffer(quadVao, InstanceBinding, instanceRing.vbo, 0L, InstanceBatch.BytesPerInstance)
    glVertexArrayVertexBuffer(groundVao, InstanceBinding, instanceRing.vbo, 0L, InstanceBatch.BytesPerInstance)
    modelRenderer.attachInstances(instanceRing.vbo)
    doodadRenderer.attachInstances(instanceRing.vbo)

    // Pass 1: terrain, decoration, and model depths as seen from the sun
    modelRenderer.renderShadows(
      lightMatrix,
      models,
      modelBaseInstance,
      () =>
        terrainRenderer.renderShadows(lightMatrix, visibleArea)
        doodadRenderer.renderShadows(lightMatrix, timeSeconds, doodadBaseInstance),
    )

    glViewport(0, 0, fbWidth, fbHeight)
    glClearColor(0.025f, 0.032f, 0.045f, 1.0f)
    glClear(GL_COLOR_BUFFER_BIT | GL_DEPTH_BUFFER_BIT | GL_STENCIL_BUFFER_BIT)

    // Pass 2a: 3D heightfield terrain and its decoration with PBR lighting, shadows, and projected Fog of War
    terrainRenderer.renderScene(
      camera = camera,
      area = visibleArea,
      worldMatrix = worldMatrix,
      lightMatrix = lightMatrix,
      fogTexture = fogTex,
      shadowTexture = modelRenderer.shadowTexture,
      fogEnabled = fogEnabled,
      placingBuilding = placingBuilding,
      mapWidth = mapWidth,
      mapHeight = mapHeight,
    )
    doodadRenderer.renderScene(
      camera = camera,
      worldMatrix = worldMatrix,
      lightMatrix = lightMatrix,
      baseInstanceOf = doodadBaseInstance,
      fogTexture = fogTex,
      shadowTexture = modelRenderer.shadowTexture,
      fogEnabled = fogEnabled,
      timeSeconds = timeSeconds,
      mapWidth = mapWidth,
      mapHeight = mapHeight,
    )

    // Pass 2b: Animated depth-tested water / glacial fjord / molten lava surface
    terrainRenderer.renderWater(
      quadVao = quadVao,
      camera = camera,
      worldMatrix = worldMatrix,
      lightMatrix = lightMatrix,
      fogTexture = fogTex,
      shadowTexture = modelRenderer.shadowTexture,
      fogEnabled = fogEnabled,
      timeSeconds = timeSeconds,
      mapWidth = mapWidth,
      mapHeight = mapHeight,
    )

    // Pass 3: ground markings tessellated over the heightfield (depth-tested against cliffs, fog-dimmed)
    glBindVertexArray(groundVao)
    glEnable(GL_DEPTH_TEST)
    glDepthFunc(GL_LEQUAL)
    glDepthMask(false)
    glEnable(GL_POLYGON_OFFSET_FILL)
    glPolygonOffset(GroundDecalSlopeOffset, GroundDecalUnitOffset)
    glEnable(GL_BLEND)
    glBlendFunc(GL_SRC_ALPHA, GL_ONE_MINUS_SRC_ALPHA)
    drawGroundBatch(groundBatch, GroundBatchIndex, worldMatrix, fogEnabled)
    glDisable(GL_POLYGON_OFFSET_FILL)
    glDepthMask(true)

    // Pass 4: 3D models sharing the depth buffer with the 3D terrain and applying the same projected fog
    modelRenderer.renderScene(
      camera,
      worldMatrix,
      lightMatrix,
      models,
      modelBaseInstance,
      fogTex,
      fogEnabled,
      mapWidth,
      mapHeight,
    )
    glBindVertexArray(quadVao)
    glDisable(GL_DEPTH_TEST)
    glEnable(GL_BLEND)

    // Pass 5: screen-space overlays (health bars, shots, drag selection box, minimap dark backing)
    drawInstancedBatch(overlayBatch, OverlayBatchIndex, screenMatrix)

    // Pass 6: GPU Minimap (top-down terrainTex + fogTex with minimap projection + instanced blips)
    glDisable(GL_BLEND)
    glProgramUniform1f(terrainProgram, ShadowStrengthLoc, 0.0f)
    glProgramUniform1i(terrainProgram, MinimapThemeLoc, terrainRenderer.theme.tag)
    drawMapQuad(terrainProgram, terrainTex, minimapMatrix)

    glEnable(GL_BLEND)
    glBlendFunc(GL_SRC_ALPHA, GL_ONE_MINUS_SRC_ALPHA)
    if fogEnabled then drawMapQuad(fogProgram, fogTex, minimapMatrix)

    drawInstancedBatch(minimapBatch, MinimapBatchIndex, screenMatrix)

    glBindVertexArray(0)
    // Fence after the last draw reading this frame's region, so the ring knows when it may be rewritten.
    instanceRing.endFrame()
  end renderFrame

  private def modelBaseInstance(model: Int): Int = instanceRing.baseInstanceOf(FirstModelBatchIndex + model)

  private def doodadBaseInstance(model: Int): Int = instanceRing.baseInstanceOf(FirstDoodadBatchIndex + model)

  /** Draws one map-sized quad (minimap terrain or fog program) sampling `texture` with the given projection matrix. */
  private def drawMapQuad(program: Int, texture: Int, matrix: Array[Float]): Unit =
    glProgramUniform2f(program, MapSizeLoc, mapWidth.toFloat, mapHeight.toFloat)
    glProgramUniformMatrix4fv(program, ViewProjLoc, false, matrix)
    glBindTextureUnit(MapTextureUnit, texture)
    glUseProgram(program)
    glDrawElements(GL_TRIANGLES, QuadIndexCount, GL_UNSIGNED_INT, 0L)
  end drawMapQuad

  /** Draws tessellated world-space ground decals sampling `heightTexture` in vertex and `fogTex` in fragment. */
  private def drawGroundBatch(
    batch: InstanceBatch,
    batchIndex: Int,
    matrix: Array[Float],
    fogEnabled: Boolean,
  ): Unit =
    if batch.count > 0 then
      glProgramUniform2f(groundSpriteProgram, MapSizeLoc, mapWidth.toFloat, mapHeight.toFloat)
      glProgramUniformMatrix4fv(groundSpriteProgram, ViewProjLoc, false, matrix)
      glProgramUniform2f(
        groundSpriteProgram,
        HeightGridSizeLoc,
        terrainRenderer.heightGridWidth.toFloat,
        terrainRenderer.heightGridHeight.toFloat,
      )
      glProgramUniform1f(groundSpriteProgram, GroundWaterLevelLoc, TerrainHeight.WaterLevel.toFloat)
      glProgramUniform1i(groundSpriteProgram, FogEnabledLoc, if fogEnabled then 1 else 0)
      glBindTextureUnit(MapTextureUnit, terrainRenderer.heightTexture)
      glBindTextureUnit(GroundFogTextureUnit, fogTex)
      glUseProgram(groundSpriteProgram)
      val baseInstance: Int = instanceRing.baseInstanceOf(batchIndex)
      glDrawElementsInstancedBaseInstance(
        GL_TRIANGLES,
        GroundGridIndexCount,
        GL_UNSIGNED_INT,
        0L,
        batch.count,
        baseInstance,
      )
  end drawGroundBatch

  private def drawInstancedBatch(batch: InstanceBatch, batchIndex: Int, matrix: Array[Float]): Unit =
    if batch.count > 0 then
      glProgramUniformMatrix4fv(spriteProgram, ViewProjLoc, false, matrix)
      glUseProgram(spriteProgram)
      // `baseinstance` offsets only the per-instance (divisor 1) attributes: this batch's slice of the ring.
      val baseInstance: Int = instanceRing.baseInstanceOf(batchIndex)
      glDrawElementsInstancedBaseInstance(GL_TRIANGLES, QuadIndexCount, GL_UNSIGNED_INT, 0L, batch.count, baseInstance)
  end drawInstancedBatch

  /** Releases all OpenGL objects and off-heap LWJGL memory buffers. */
  def dispose(): Unit =
    terrainRenderer.dispose()
    glDeleteProgram(terrainProgram)
    glDeleteProgram(groundSpriteProgram)
    glDeleteProgram(spriteProgram)
    glDeleteProgram(fogProgram)
    glDeleteTextures(terrainTex)
    glDeleteTextures(fogTex)
    modelRenderer.dispose()
    doodadRenderer.dispose()
    instanceRing.dispose()
    glDeleteBuffers(groundGridEbo)
    glDeleteBuffers(groundGridVbo)
    glDeleteVertexArrays(groundVao)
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
  private inline val ViewProjLoc = 1
  private inline val HeightGridSizeLoc = 2
  private inline val ShadowStrengthLoc = 3
  private inline val GroundWaterLevelLoc = 3
  private inline val MinimapThemeLoc = 4
  private inline val FogEnabledLoc = 6
  private inline val MapTextureUnit = 0
  private inline val GroundFogTextureUnit = 1

  private inline val CornerComponents = 2
  private inline val CornerStrideBytes = 8
  private inline val Vec4Components = 4
  private inline val Vec4Bytes = 16
  private inline val InitialInstancesPerFrame = 4096
  private inline val GroundGridCells = 10
  private inline val GroundGridIndexCount = GroundGridCells * GroundGridCells * 6
  private inline val GroundDecalSlopeOffset = -1.0f
  private inline val GroundDecalUnitOffset = -2.0f

  private val QuadVertices: Array[Float] = Array(
    -1.0f, -1.0f,
    1.0f, -1.0f,
    1.0f, 1.0f,
    -1.0f, 1.0f,
  )
  private val QuadIndices: Array[Int] = Array(0, 1, 2, 0, 2, 3)

  private val GroundGridData: (Array[Float], Array[Int]) = buildDecalGrid(GroundGridCells)
  private val GroundGridVertices: Array[Float] = GroundGridData._1
  private val GroundGridIndices: Array[Int] = GroundGridData._2

  private def buildDecalGrid(cells: Int): (Array[Float], Array[Int]) =
    val vertsPerSide: Int = cells + 1
    val verts: Array[Float] = new Array[Float](vertsPerSide * vertsPerSide * 2)
    var vPos: Int = 0
    var gy: Int = 0
    while gy <= cells do
      val y: Float = -1.0f + 2.0f * (gy.toFloat / cells.toFloat)
      var gx: Int = 0
      while gx <= cells do
        val x: Float = -1.0f + 2.0f * (gx.toFloat / cells.toFloat)
        verts(vPos) = x
        verts(vPos + 1) = y
        vPos += 2
        gx += 1
      gy += 1
    val indices: Array[Int] = new Array[Int](cells * cells * 6)
    var iPos: Int = 0
    var cy: Int = 0
    while cy < cells do
      var cx: Int = 0
      while cx < cells do
        val i00: Int = cy * vertsPerSide + cx
        val i10: Int = i00 + 1
        val i01: Int = i00 + vertsPerSide
        val i11: Int = i01 + 1
        indices(iPos) = i00
        indices(iPos + 1) = i10
        indices(iPos + 2) = i11
        indices(iPos + 3) = i00
        indices(iPos + 4) = i11
        indices(iPos + 5) = i01
        iPos += 6
        cx += 1
      cy += 1
    (verts, indices)
  end buildDecalGrid

  def create(map: StaticMap): GlBattlefieldRenderer =
    create(map, TerrainHeight.fromMap(map), MapTheme.FrontierCanyon, Vector.empty, Vector.empty)
  end create

  def create(map: StaticMap, terrainHeight: TerrainHeight): GlBattlefieldRenderer =
    create(map, terrainHeight, MapTheme.FrontierCanyon, Vector.empty, Vector.empty)
  end create

  def create(
    map: StaticMap,
    terrainHeight: TerrainHeight,
    theme: MapTheme,
    mainBasePositions: Vector[(Double, Double)],
    landmarks: Vector[MapLandmark],
  ): GlBattlefieldRenderer =
    val terrainProg: Int = GlShaders.compileProgram(GlShaders.TerrainVert, GlShaders.TerrainFrag, "terrain")
    val groundSpriteProg: Int =
      GlShaders.compileProgram(GlShaders.GroundSpriteVert, GlShaders.GroundSpriteFrag, "ground sprite")
    val spriteProg: Int = GlShaders.compileProgram(GlShaders.SpriteVert, GlShaders.SpriteFrag, "sprite")
    val fogProg: Int = GlShaders.compileProgram(GlShaders.FogVert, GlShaders.FogFrag, "fog")
    val terrainRenderer: GlTerrainRenderer =
      GlTerrainRenderer.create(map, terrainHeight, theme, mainBasePositions)

    // Immutable static geometry: flags = 0 means "never written by the CPU again".
    val quadVbo: Int = glCreateBuffers()
    glNamedBufferStorage(quadVbo, QuadVertices, 0)
    val quadEbo: Int = glCreateBuffers()
    glNamedBufferStorage(quadEbo, QuadIndices, 0)

    val groundGridVbo: Int = glCreateBuffers()
    glNamedBufferStorage(groundGridVbo, GroundGridVertices, 0)
    val groundGridEbo: Int = glCreateBuffers()
    glNamedBufferStorage(groundGridEbo, GroundGridIndices, 0)

    val instanceRing: InstanceRingBuffer = InstanceRingBuffer.create(InitialInstancesPerFrame)

    val vao: Int = createSpriteVao(quadVbo, quadEbo, instanceRing.vbo)
    val groundVao: Int = createSpriteVao(groundGridVbo, groundGridEbo, instanceRing.vbo)

    val terrainTex: Int = createMapTexture(map, GL_RGBA8, GL_NEAREST)
    val terrainBuf: ByteBuffer = MemoryUtil.memAlloc(map.width * map.height * TerrainData.ChannelsPerTile)
    try
      val citadelCenters: Vector[(Double, Double)] =
        if TerrainMesh.hasArmoredBases(theme) then mainBasePositions else Vector.empty
      TerrainData.writeIntoBuffer(map, terrainBuf, citadelCenters)
      glPixelStorei(GL_UNPACK_ALIGNMENT, 1)
      glTextureSubImage2D(terrainTex, 0, 0, 0, map.width, map.height, GL_RGBA, GL_UNSIGNED_BYTE, terrainBuf)
    finally MemoryUtil.memFree(terrainBuf)

    // GL_LINEAR for smooth fog edges; cleared to 0 (Unexplored) on the GPU, no zeroed CPU buffer needed.
    val fogTex: Int = createMapTexture(map, GL_R8, GL_LINEAR)
    glClearTexImage(fogTex, 0, GL_RED, GL_UNSIGNED_BYTE, null: ByteBuffer | Null)

    new GlBattlefieldRenderer(
      mapWidth = map.width,
      mapHeight = map.height,
      terrainHeight = terrainHeight,
      terrainRenderer = terrainRenderer,
      terrainProgram = terrainProg,
      groundSpriteProgram = groundSpriteProg,
      spriteProgram = spriteProg,
      fogProgram = fogProg,
      quadVao = vao,
      quadVbo = quadVbo,
      quadEbo = quadEbo,
      groundVao = groundVao,
      groundGridVbo = groundGridVbo,
      groundGridEbo = groundGridEbo,
      instanceRing = instanceRing,
      terrainTex = terrainTex,
      fogTex = fogTex,
      modelRenderer = GlModelRenderer.create(ModelLibrary.loadAll(), theme),
      doodadRenderer = GlDoodadRenderer.create(
        DoodadLayout.build(map, terrainHeight, theme, mainBasePositions, landmarks),
        theme,
      ),
    )
  end create

  /** Column-major matrix for flat drawing: scales by `scale`, offsets to `(leftPx, topPx)`, then to clip space. */
  private def flatProjection(leftPx: Double, topPx: Double, scale: Double, viewport: Viewport): Array[Float] =
    val sx: Double = 2.0 / viewport.width
    val sy: Double = -2.0 / viewport.height
    Array(
      (sx * scale).toFloat,
      0.0f,
      0.0f,
      0.0f,
      0.0f,
      (sy * scale).toFloat,
      0.0f,
      0.0f,
      0.0f,
      0.0f,
      1.0f,
      0.0f,
      (sx * leftPx - 1.0).toFloat,
      (sy * topPx + 1.0).toFloat,
      0.0f,
      1.0f,
    )
  end flatProjection

  /** Builds a VAO binding per-vertex corner geometry and per-instance attributes from `instanceVbo`. */
  private def createSpriteVao(vertexVbo: Int, elementEbo: Int, instanceVbo: Int): Int =
    val vao: Int = glCreateVertexArrays()
    glVertexArrayElementBuffer(vao, elementEbo)

    glVertexArrayVertexBuffer(vao, QuadBinding, vertexVbo, 0L, CornerStrideBytes)
    glEnableVertexArrayAttrib(vao, CornerAttrib)
    glVertexArrayAttribFormat(vao, CornerAttrib, CornerComponents, GL_FLOAT, false, 0)
    glVertexArrayAttribBinding(vao, CornerAttrib, QuadBinding)

    glVertexArrayVertexBuffer(vao, InstanceBinding, instanceVbo, 0L, InstanceBatch.BytesPerInstance)
    glVertexArrayBindingDivisor(vao, InstanceBinding, 1)
    defineInstanceAttrib(vao, RectAttrib, 0)
    defineInstanceAttrib(vao, ColorAttrib, 1)
    defineInstanceAttrib(vao, ParamsAttrib, 2)
    vao
  end createSpriteVao

  /** Declares per-instance `vec4` attribute `attrib` as the `vec4Index`-th vec4 of each 64-byte instance record. */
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
