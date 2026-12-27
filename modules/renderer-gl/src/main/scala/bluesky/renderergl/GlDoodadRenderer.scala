package bluesky.renderergl

import bluesky.core.scenario.MapTheme
import bluesky.ui.{ Camera, Rotation }
import org.lwjgl.opengl.GL46C.*

/** Draws the map's decorations with one instanced call per model, once into the shadow map and once into the scene.
  *
  * Decorations never change, but only the ones near the picture are sent to the GPU: `collectVisible` packs them into
  * one `InstanceBatch` per model each frame, to be streamed along with the units.
  */
final class GlDoodadRenderer private (
  sceneProgram: Int,
  shadowProgram: Int,
  buffers: GlModelBuffers,
  cells: Vector[GlDoodadRenderer.Cell],
  theme: MapTheme,
):
  import GlDoodadRenderer.*

  private val batches: Array[InstanceBatch] = Array.fill(DoodadLibrary.Count)(new InstanceBatch(InitialBatchCapacity))

  def batchFor(model: Int): InstanceBatch = batches(model)

  /** Packs everything that can influence what is visible in `area`; must run before the instances are uploaded. */
  def collectVisible(area: MapArea): Unit =
    batches.foreach(_.clear())
    cells.foreach: cell =>
      if cell.area.overlaps(area) then
        var i: Int = 0
        while i < cell.doodads.length do
          val d: Doodad = cell.doodads(i)
          val heading: Rotation = cell.headings(i)
          batches(d.model).pushRecord(
            d.x,
            d.y,
            d.z,
            d.scale,
            d.tintR,
            d.tintG,
            d.tintB,
            0.0f,
            heading.cos,
            heading.sin,
            0.0f,
            0.0f,
            0.0f,
          )
          i += 1
  end collectVisible

  def attachInstances(instanceVbo: Int): Unit = buffers.attachInstances(instanceVbo)

  /** Renders depths from the sun into the currently bound shadow framebuffer. */
  def renderShadows(lightMatrix: Array[Float], timeSeconds: Float, baseInstanceOf: Int => Int): Unit =
    glEnable(GL_POLYGON_OFFSET_FILL)
    glPolygonOffset(ShadowSlopeBias, ShadowConstantBias)
    glProgramUniformMatrix4fv(shadowProgram, ViewProjLoc, false, lightMatrix)
    glProgramUniform1f(shadowProgram, TimeLoc, timeSeconds)
    buffers.drawAll(shadowProgram, ShapeLoc, batchFor, baseInstanceOf)
    glDisable(GL_POLYGON_OFFSET_FILL)
  end renderShadows

  def renderScene(
    camera: Camera,
    worldMatrix: Array[Float],
    lightMatrix: Array[Float],
    baseInstanceOf: Int => Int,
    fogTexture: Int,
    shadowTexture: Int,
    fogEnabled: Boolean,
    timeSeconds: Float,
    mapWidth: Int,
    mapHeight: Int,
  ): Unit =
    val (eyeX, eyeY, eyeZ) = camera.eye
    glProgramUniform2f(sceneProgram, MapSizeLoc, mapWidth.toFloat, mapHeight.toFloat)
    glProgramUniformMatrix4fv(sceneProgram, ViewProjLoc, false, worldMatrix)
    glProgramUniformMatrix4fv(sceneProgram, LightMatrixLoc, false, lightMatrix)
    glProgramUniform3f(sceneProgram, EyeLoc, eyeX.toFloat, eyeY.toFloat, eyeZ.toFloat)
    glProgramUniform3f(sceneProgram, SunLoc, SunLight.DirectionX, SunLight.DirectionY, SunLight.DirectionZ)
    glProgramUniform1i(sceneProgram, FogEnabledLoc, if fogEnabled then 1 else 0)
    glProgramUniform1f(sceneProgram, TimeLoc, timeSeconds)
    glProgramUniform1i(sceneProgram, ThemeLoc, theme.tag)
    glBindTextureUnit(FogTextureUnit, fogTexture)
    glBindTextureUnit(ShadowTextureUnit, shadowTexture)
    buffers.drawAll(sceneProgram, ShapeLoc, batchFor, baseInstanceOf)
  end renderScene

  def dispose(): Unit =
    glDeleteProgram(sceneProgram)
    glDeleteProgram(shadowProgram)
    buffers.dispose()
  end dispose

end GlDoodadRenderer

object GlDoodadRenderer:
  // Uniform locations and texture units (match `layout(...)` in the doodad shaders)
  private inline val MapSizeLoc = 0
  private inline val ViewProjLoc = 1
  private inline val LightMatrixLoc = 2
  private inline val ShapeLoc = 3
  private inline val EyeLoc = 4
  private inline val SunLoc = 5
  private inline val FogEnabledLoc = 6
  private inline val TimeLoc = 7
  private inline val ThemeLoc = 8
  private inline val FogTextureUnit = 0
  private inline val ShadowTextureUnit = 1

  private inline val ShadowSlopeBias = 1.5f
  private inline val ShadowConstantBias = 3.0f
  private inline val InitialBatchCapacity = 128
  private inline val CellTiles = 8

  /** Decorations of one square of the map, skipped together when it is out of view. */
  private final case class Cell(area: MapArea, doodads: Array[Doodad], headings: Array[Rotation])

  def create(doodads: Vector[Doodad], theme: MapTheme): GlDoodadRenderer =
    val cells: Vector[Cell] = doodads
      .groupBy(d => ((d.x / CellTiles).toInt, (d.y / CellTiles).toInt))
      .toVector
      .sortBy((key, _) => key)
      .map: (key, inCell) =>
        val (cx, cy) = key
        Cell(
          area = MapArea(cx * CellTiles, cy * CellTiles, (cx + 1) * CellTiles, (cy + 1) * CellTiles),
          doodads = inCell.toArray,
          headings = inCell.map(d => Rotation.ofAngle(d.heading.toDouble)).toArray,
        )
    new GlDoodadRenderer(
      GlShaders.compileProgram(GlShaders.DoodadVert, GlShaders.DoodadFrag, "doodad"),
      GlShaders.compileProgram(GlShaders.DoodadVert, GlShaders.Terrain3dShadowFrag, "doodad shadow"),
      GlModelBuffers.create(DoodadLibrary.loadAll()),
      cells,
      theme,
    )
  end create

end GlDoodadRenderer
