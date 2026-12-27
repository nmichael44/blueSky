#version 460 core
in vec2 vWorldPos;
layout(binding = 0) uniform sampler2D uTerrainTex;
layout(binding = 1) uniform sampler2DShadow uShadowMap;
layout(location = 0) uniform vec2 uMapSize;
layout(location = 2) uniform mat4 uLightViewProj;
layout(location = 3) uniform float uShadowStrength; // 0 for the minimap
out vec4 FragColor;

#include "shadow_sample.glsl"

vec4 sampleTile(ivec2 tc) {
  ivec2 clamped = clamp(tc, ivec2(0), ivec2(uMapSize) - ivec2(1));
  return texelFetch(uTerrainTex, clamped, 0);
}

// Top-down minimap terrain shader matching the 3D frontier canyon biome palette.
void main() {
  ivec2 tc = ivec2(floor(vWorldPos));
  vec2 f = fract(vWorldPos);
  vec4 tile = sampleTile(tc);
  float kind = tile.r;
  float elev = tile.g;
  float vari = (tile.b - 0.5) * 0.04;

  vec3 col;
  if (kind > 0.75) {
    // Sculpted rock cliffs and canyon walls
    col = vec3(0.14, 0.12, 0.10) + vec3(elev * 0.04) + vec3(vari * 0.5);
  } else if (kind > 0.25) {
    // Ramps and passes
    col = vec3(0.39, 0.34, 0.26) + vec3(elev * 0.08) + vec3(vari);
  } else {
    // Rich olive-earth low ground vs warm sandstone high-ground plateaus
    vec3 lowBase = vec3(0.24, 0.26, 0.19);
    vec3 highBase = vec3(0.42, 0.38, 0.30);
    col = mix(lowBase, highBase, clamp(elev * 1.8, 0.0, 1.0)) + vec3(vari);
  }

  // Subtle directional cliff drop shadow from south-west sun (shadows fall north-east)
  vec4 southTile = sampleTile(tc + ivec2(0, 1));
  vec4 westTile = sampleTile(tc + ivec2(-1, 0));
  float southHigher = step(0.2, southTile.g - elev) + step(0.75, southTile.r) * step(kind, 0.75);
  float westHigher = step(0.2, westTile.g - elev) + step(0.75, westTile.r) * step(kind, 0.75);
  if (southHigher > 0.5) {
    col *= mix(0.65, 1.0, smoothstep(1.0, 0.65, f.y));
  }
  if (westHigher > 0.5) {
    col *= mix(0.72, 1.0, smoothstep(0.0, 0.35, f.x));
  }

  if (uShadowStrength > 0.0) {
    float sun = sunVisibility(uShadowMap, uLightViewProj * vec4(vWorldPos, 0.0, 1.0));
    col *= mix(1.0 - uShadowStrength, 1.0, sun);
  }

  FragColor = vec4(col, 1.0);
}
