package bluesky.renderergl

import munit.FunSuite

final class GlShadersSuite extends FunSuite:

  test("all OpenGL 3.30 Core shader resources load cleanly from classpath"):
    val shaders: Vector[String] = Vector(
      GlShaders.TerrainVert,
      GlShaders.TerrainFrag,
      GlShaders.SpriteVert,
      GlShaders.SpriteFrag,
      GlShaders.FogVert,
      GlShaders.FogFrag,
    )
    shaders.foreach: src =>
      assert(src.startsWith("#version 330 core"))
      assert(src.contains("void main()"))

    assert(GlShaders.SpriteFrag.contains("switch (shape)"))

end GlShadersSuite
