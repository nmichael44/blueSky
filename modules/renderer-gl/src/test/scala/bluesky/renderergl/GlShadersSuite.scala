package bluesky.renderergl

import munit.FunSuite

final class GlShadersSuite extends FunSuite:

  test("all OpenGL 4.60 Core shader resources load cleanly from classpath"):
    val shaders: Vector[String] = Vector(
      GlShaders.TerrainVert,
      GlShaders.TerrainFrag,
      GlShaders.SpriteVert,
      GlShaders.SpriteFrag,
      GlShaders.FogVert,
      GlShaders.FogFrag,
      GlShaders.ModelVert,
      GlShaders.ModelFrag,
      GlShaders.ModelShadowFrag,
    )
    shaders.foreach: src =>
      assert(src.startsWith("#version 460 core"))
      assert(src.contains("void main()"))
      assert(!src.contains("#include"), "includes are expanded")

    assert(GlShaders.SpriteFrag.contains("switch (shape)"))
    // Explicit locations/bindings must match the constants GlBattlefieldRenderer passes to glProgramUniform*.
    assert(GlShaders.TerrainVert.contains("layout(location = 0) uniform vec2 uMapSize"))
    assert(GlShaders.TerrainFrag.contains("layout(location = 0) uniform vec2 uMapSize"))
    assert(GlShaders.FogFrag.contains("layout(location = 0) uniform vec2 uMapSize"))
    assert(GlShaders.TerrainVert.contains("layout(location = 1) uniform mat4 uViewProj"))
    assert(GlShaders.SpriteVert.contains("layout(location = 1) uniform mat4 uViewProj"))
    assert(GlShaders.TerrainFrag.contains("layout(binding = 0) uniform sampler2D"))
    assert(GlShaders.FogFrag.contains("layout(binding = 0) uniform sampler2D"))

end GlShadersSuite
