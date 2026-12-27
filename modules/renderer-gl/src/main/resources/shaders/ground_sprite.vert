#version 460 core
layout(location = 0) in vec2 aUnitPos;
layout(location = 1) in vec4 aRect;
layout(location = 2) in vec4 aColor;
layout(location = 3) in vec4 aParams; // cos and sin of the heading, shape id, shape parameter

layout(binding = 0) uniform sampler2D uHeightTex;
layout(location = 1) uniform mat4 uViewProj;
layout(location = 2) uniform vec2 uHeightGridSize; // (mapWidth * 4 + 1, mapHeight * 4 + 1)
layout(location = 3) uniform float uWaterLevel;

out vec2 vLocal;
out vec4 vColor;
out vec4 vParams;
flat out vec2 vHalfSize;
out vec2 vWorldXY;

const float GroundDecalLift = 0.055;

void main() {
  vLocal = aUnitPos;
  vColor = aColor;
  vParams = aParams;
  vHalfSize = aRect.zw;

  float c = aParams.x;
  float s = aParams.y;
  vec2 scaled = aUnitPos * aRect.zw;
  vec2 rotated = vec2(scaled.x * c - scaled.y * s, scaled.x * s + scaled.y * c);
  vec2 worldXY = aRect.xy + rotated;
  vWorldXY = worldXY;
  // 4 = TerrainHeight.Subdivisions
  vec2 uv = (worldXY * 4.0 + 0.5) / uHeightGridSize;
  float groundZ = max(uWaterLevel, texture(uHeightTex, uv).r);
  gl_Position = uViewProj * vec4(worldXY, groundZ + GroundDecalLift, 1.0);
}
