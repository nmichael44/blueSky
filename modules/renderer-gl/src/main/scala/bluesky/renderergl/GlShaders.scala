package bluesky.renderergl

import java.io.InputStream
import java.nio.charset.StandardCharsets
import org.lwjgl.opengl.GL46C.*

/** Loads and compiles OpenGL 4.60 Core GLSL shaders from classpath resources under `shaders/`. */
object GlShaders:
  private inline val TerrainVertPath = "/shaders/terrain.vert"
  private inline val TerrainFragPath = "/shaders/terrain.frag"
  private inline val SpriteVertPath = "/shaders/sprite.vert"
  private inline val SpriteFragPath = "/shaders/sprite.frag"
  private inline val FogFragPath = "/shaders/fog.frag"

  val TerrainVert: String = loadResource(TerrainVertPath)
  val TerrainFrag: String = loadResource(TerrainFragPath)
  val SpriteVert: String = loadResource(SpriteVertPath)
  val SpriteFrag: String = loadResource(SpriteFragPath)
  val FogVert: String = TerrainVert
  val FogFrag: String = loadResource(FogFragPath)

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

  private def loadResource(path: String): String =
    val stream: InputStream | Null = getClass.getResourceAsStream(path)
    if stream eq null then throw IllegalStateException(s"Missing shader resource: $path")
    try new String(stream.readAllBytes(), StandardCharsets.UTF_8)
    finally stream.close()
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
