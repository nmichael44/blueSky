package bluesky.renderergl

import java.io.InputStream
import java.nio.charset.StandardCharsets
import org.lwjgl.opengl.GL46C.*
import scala.util.matching.Regex

/** Loads and compiles OpenGL 4.60 Core GLSL shaders from classpath resources under `shaders/`. */
object GlShaders:
  private inline val TerrainVertPath = "/shaders/terrain.vert"
  private inline val TerrainFragPath = "/shaders/terrain.frag"
  private inline val Terrain3dVertPath = "/shaders/terrain3d.vert"
  private inline val Terrain3dFragPath = "/shaders/terrain3d.frag"
  private inline val Terrain3dShadowVertPath = "/shaders/terrain3d_shadow.vert"
  private inline val Terrain3dShadowFragPath = "/shaders/terrain3d_shadow.frag"
  private inline val WaterVertPath = "/shaders/water.vert"
  private inline val WaterFragPath = "/shaders/water.frag"
  private inline val GroundSpriteVertPath = "/shaders/ground_sprite.vert"
  private inline val GroundSpriteFragPath = "/shaders/ground_sprite.frag"
  private inline val SpriteVertPath = "/shaders/sprite.vert"
  private inline val SpriteFragPath = "/shaders/sprite.frag"
  private inline val FogFragPath = "/shaders/fog.frag"
  private inline val ModelVertPath = "/shaders/model.vert"
  private inline val ModelFragPath = "/shaders/model.frag"
  private inline val ModelShadowFragPath = "/shaders/model_shadow.frag"
  private inline val DoodadVertPath = "/shaders/doodad.vert"
  private inline val DoodadFragPath = "/shaders/doodad.frag"
  private val IncludeLine: Regex = """(?m)^#include "([^"]+)"$""".r

  val TerrainVert: String = loadResource(TerrainVertPath)
  val TerrainFrag: String = loadResource(TerrainFragPath)
  val Terrain3dVert: String = loadResource(Terrain3dVertPath)
  val Terrain3dFrag: String = loadResource(Terrain3dFragPath)
  val Terrain3dShadowVert: String = loadResource(Terrain3dShadowVertPath)
  val Terrain3dShadowFrag: String = loadResource(Terrain3dShadowFragPath)
  val WaterVert: String = loadResource(WaterVertPath)
  val WaterFrag: String = loadResource(WaterFragPath)
  val GroundSpriteVert: String = loadResource(GroundSpriteVertPath)
  val GroundSpriteFrag: String = loadResource(GroundSpriteFragPath)
  val SpriteVert: String = loadResource(SpriteVertPath)
  val SpriteFrag: String = loadResource(SpriteFragPath)
  val FogVert: String = TerrainVert
  val FogFrag: String = loadResource(FogFragPath)
  val ModelVert: String = loadResource(ModelVertPath)
  val ModelFrag: String = loadResource(ModelFragPath)
  val ModelShadowFrag: String = loadResource(ModelShadowFragPath)
  val DoodadVert: String = loadResource(DoodadVertPath)
  val DoodadFrag: String = loadResource(DoodadFragPath)

  /** Compiles vertex + fragment sources into a linked OpenGL 4.6 program, failing fast on shader errors. */
  def compileProgram(vertexSrc: String, fragmentSrc: String, label: String): Int =
    val vs: Int = compileStage(GL_VERTEX_SHADER, vertexSrc, s"$label vertex")
    val fs: Int = compileStage(GL_FRAGMENT_SHADER, fragmentSrc, s"$label fragment")
    val program: Int = glCreateProgram()
    glAttachShader(program, vs)
    glAttachShader(program, fs)
    glLinkProgram(program)
    glDeleteShader(vs)
    glDeleteShader(fs)
    if glGetProgrami(program, GL_LINK_STATUS) == 0 then
      val log: String = glGetProgramInfoLog(program)
      glDeleteProgram(program)
      throw IllegalStateException(s"OpenGL link failed ($label): $log")
    program
  end compileProgram

  /** Reads a shader and expands its `#include "file"` lines from the same folder (GLSL has no includes of its own). */
  private def loadResource(path: String): String =
    val stream: InputStream | Null = getClass.getResourceAsStream(path)
    if stream eq null then throw IllegalStateException(s"Missing shader resource: $path")
    val source: String =
      try new String(stream.readAllBytes(), StandardCharsets.UTF_8).replace("\r\n", "\n").nn
      finally stream.close()
    IncludeLine.replaceAllIn(source, m => Regex.quoteReplacement(loadResource(s"/shaders/${m.group(1)}")))
  end loadResource

  private def compileStage(stage: Int, source: String, label: String): Int =
    val shader: Int = glCreateShader(stage)
    glShaderSource(shader, source)
    glCompileShader(shader)
    if glGetShaderi(shader, GL_COMPILE_STATUS) == 0 then
      val log: String = glGetShaderInfoLog(shader)
      glDeleteShader(shader)
      throw IllegalStateException(s"OpenGL compile failed ($label): $log")
    shader
  end compileStage

end GlShaders
