package bluesky.renderergl

import bluesky.core.model.{ GameState, PlayerId, UnitKindId }
import bluesky.core.scenario.{ Scenario, ScenarioRegistry }
import bluesky.engine.RenderFrame
import bluesky.ui.*
import java.awt.image.BufferedImage
import java.io.File
import java.nio.ByteBuffer
import javax.imageio.ImageIO
import org.lwjgl.glfw.GLFW.*
import org.lwjgl.opengl.GL
import org.lwjgl.opengl.GL46C.*
import org.lwjgl.system.MemoryUtil

/** Developer tool: renders maps with the real battlefield renderer into PNG files, without the HUD.
  *
  * Arguments: `<output folder> <scenario>:<name>:<focus x>:<focus y>:<distance>[:play] ...`, where `play` adds player
  * 1's fog of war and the build grid.
  */
object MapShots:
  private inline val Width = 1600
  private inline val Height = 900
  private inline val Samples = 4
  private inline val WarmupFrames = 3
  private inline val TimedFrames = 40

  def main(args: Array[String]): Unit =
    val out: File = File(args(0))
    out.mkdirs()
    if !glfwInit() then throw IllegalStateException("GLFW init failed")
    glfwWindowHint(GLFW_VISIBLE, GLFW_FALSE)
    glfwWindowHint(GLFW_CONTEXT_VERSION_MAJOR, 4)
    glfwWindowHint(GLFW_CONTEXT_VERSION_MINOR, 6)
    glfwWindowHint(GLFW_OPENGL_PROFILE, GLFW_OPENGL_CORE_PROFILE)
    glfwWindowHint(GLFW_SAMPLES, Samples)
    glfwWindowHint(GLFW_STENCIL_BITS, 8)
    val window: Long = glfwCreateWindow(Width, Height, "shots", MemoryUtil.NULL, MemoryUtil.NULL)
    if window == MemoryUtil.NULL then throw IllegalStateException("No window")
    glfwMakeContextCurrent(window)
    glfwSwapInterval(0)
    GL.createCapabilities()
    glEnable(GL_MULTISAMPLE)
    println(glGetString(GL_RENDERER))
    args.drop(1).map(_.split(':')).toVector.groupBy(_(0)).foreach((id, shots) => shootScenario(id, shots, out))
    glfwDestroyWindow(window)
    glfwTerminate()
  end main

  private def shootScenario(id: String, shots: Vector[Array[String]], out: File): Unit =
    val scenario: Scenario = ScenarioRegistry.find(id).getOrElse(throw IllegalArgumentException(id))
    val t0: Long = System.nanoTime()
    val terrain: TerrainHeight = TerrainHeight.fromMap(scenario.rules.map)
    val renderer: GlBattlefieldRenderer = GlBattlefieldRenderer.create(
      scenario.rules.map,
      terrain,
      scenario.theme,
      scenario.basePositions.valuesIterator.map(p => (p.x.toDouble, p.y.toDouble)).toVector,
      scenario.landmarks,
    )
    glFinish()
    println(s"$id: renderer created in ${(System.nanoTime() - t0) / 1000000} ms")
    val state: GameState = scenario.buildInitialState(Scenario.DefaultSeed)
    val kinds = SpriteKind.resolveAll(scenario.rules, SpriteKind.DefaultCatalog)
    val ground: InstanceBatch = new InstanceBatch()
    val models: ModelBatches = new ModelBatches()
    val overlay: InstanceBatch = new InstanceBatch()
    val minimap: InstanceBatch = new InstanceBatch()
    val map = scenario.rules.map
    val mm: MinimapRect = Minimap.layoutFor(Width.toDouble, Height.toDouble, map.width, map.height)
    shots.foreach: shot =>
      val viewport: Viewport = Viewport(Width.toDouble, Height.toDouble, 0.0)
      val camera: Camera = Camera(shot(2).toDouble, shot(3).toDouble, shot(4).toDouble, viewport)
        .clampedToMap(map.width, map.height, terrain.maxHeight)
      val play: Boolean = shot.length > 5
      if play then state.fogOfWar.get(1).foreach(renderer.updateFogIfNeeded(0L, _))
      overlay.clear()
      BattlefieldPacker.pack(
        ground = ground,
        models = models,
        overlay = overlay,
        camera = camera,
        frame = RenderFrame(state, state, 0L),
        rules = scenario.rules,
        spriteKinds = kinds,
        controlledPlayer = PlayerId(1),
        visionOpt = None,
        selected = Set.empty,
        pendingBuildKind = Option.empty[UnitKindId],
        cursorWorld = (0.0, 0.0),
        alpha = 1.0,
        timeSeconds = 3.0f,
        nowNanos = 0L,
        tracers = Vector.empty,
        splashes = Vector.empty,
        headings = new HeadingCache(),
        terrain = terrain,
        projectileArcs = new ProjectileArcCache(),
      )
      def frame(): Unit =
        renderer.renderFrame(Width, Height, camera, ground, models, overlay, mm, minimap, play, play, 3.0f)
      (0 until WarmupFrames).foreach(_ => frame())
      glFinish()
      val start: Long = System.nanoTime()
      (0 until TimedFrames).foreach(_ => frame())
      glFinish()
      val ms: Double = (System.nanoTime() - start) / 1e6 / TimedFrames
      save(File(out, s"${shot(1)}.png"))
      println(f"${shot(1)}: $ms%.2f ms per frame, GL error ${glGetError()}")
    renderer.dispose()
  end shootScenario

  private def save(file: File): Unit =
    val pixels: ByteBuffer = MemoryUtil.memAlloc(Width * Height * 4)
    glReadPixels(0, 0, Width, Height, GL_RGBA, GL_UNSIGNED_BYTE, pixels)
    val image: BufferedImage = BufferedImage(Width, Height, BufferedImage.TYPE_INT_RGB)
    for y <- 0 until Height; x <- 0 until Width do
      val i: Int = (y * Width + x) * 4
      val rgb: Int = ((pixels.get(i) & 255) << 16) | ((pixels.get(i + 1) & 255) << 8) | (pixels.get(i + 2) & 255)
      image.setRGB(x, Height - 1 - y, rgb)
    ImageIO.write(image, "png", file)
    MemoryUtil.memFree(pixels)
  end save

end MapShots
