package bluesky.renderergl

import munit.FunSuite

final class GlShadersSuite extends FunSuite:

  test("all OpenGL 4.60 Core shader resources load cleanly from classpath"):
    val shaders: Vector[String] = Vector(
      GlShaders.TerrainVert,
      GlShaders.TerrainFrag,
      GlShaders.Terrain3dVert,
      GlShaders.Terrain3dFrag,
      GlShaders.Terrain3dShadowVert,
      GlShaders.Terrain3dShadowFrag,
      GlShaders.WaterVert,
      GlShaders.WaterFrag,
      GlShaders.GroundSpriteVert,
      GlShaders.GroundSpriteFrag,
      GlShaders.SpriteVert,
      GlShaders.SpriteFrag,
      GlShaders.FogVert,
      GlShaders.FogFrag,
      GlShaders.ModelVert,
      GlShaders.ModelFrag,
      GlShaders.ModelShadowFrag,
      GlShaders.DoodadVert,
      GlShaders.DoodadFrag,
    )
    shaders.foreach: src =>
      assert(src.startsWith("#version 460 core"))
      assert(src.contains("void main()"))
      assert(!src.contains("#include"), "includes are expanded")

    assert(GlShaders.SpriteFrag.contains("switch (shape)"))
    // Explicit locations/bindings must match the constants GlBattlefieldRenderer & GlTerrainRenderer pass.
    assert(GlShaders.TerrainVert.contains("layout(location = 0) uniform vec2 uMapSize"))
    assert(GlShaders.TerrainFrag.contains("layout(location = 0) uniform vec2 uMapSize"))
    assert(GlShaders.Terrain3dFrag.contains("layout(location = 0) uniform vec2 uMapSize"))
    assert(GlShaders.Terrain3dVert.contains("layout(location = 1) uniform mat4 uViewProj"))
    assert(GlShaders.Terrain3dFrag.contains("layout(location = 2) uniform mat4 uLightViewProj"))
    assert(GlShaders.Terrain3dFrag.contains("layout(location = 7) uniform float uGridStrength"))
    assert(GlShaders.Terrain3dFrag.contains("layout(location = 8) uniform int uTheme"))
    assert(GlShaders.DoodadVert.contains("layout(location = 3) uniform vec3 uShape"))
    assert(GlShaders.DoodadVert.contains("layout(location = 7) uniform float uTime"))
    assert(GlShaders.DoodadFrag.contains("layout(location = 8) uniform int uTheme"))
    assert(GlShaders.WaterVert.contains("layout(location = 3) uniform float uWaterLevel"))
    assert(GlShaders.WaterFrag.contains("layout(binding = 2) uniform sampler2D uHeightTex"))
    assert(GlShaders.WaterFrag.contains("layout(location = 8) uniform int uTheme"))
    assert(GlShaders.TerrainFrag.contains("layout(location = 4) uniform int uTheme"))
    assert(GlShaders.GroundSpriteVert.contains("layout(binding = 0) uniform sampler2D uHeightTex"))
    assert(GlShaders.GroundSpriteVert.contains("layout(location = 2) uniform vec2 uHeightGridSize"))
    assert(GlShaders.GroundSpriteFrag.contains("layout(binding = 1) uniform sampler2D uFogTex"))
    assert(GlShaders.GroundSpriteFrag.contains("layout(location = 6) uniform int uFogEnabled"))
    assert(GlShaders.GroundSpriteFrag.contains("switch (shape)"))
    assert(GlShaders.FogFrag.contains("layout(location = 0) uniform vec2 uMapSize"))
    assert(GlShaders.TerrainVert.contains("layout(location = 1) uniform mat4 uViewProj"))
    assert(GlShaders.SpriteVert.contains("layout(location = 1) uniform mat4 uViewProj"))
    assert(GlShaders.TerrainFrag.contains("layout(binding = 0) uniform sampler2D"))
    assert(GlShaders.FogFrag.contains("layout(binding = 0) uniform sampler2D"))

end GlShadersSuite
