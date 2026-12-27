#version 460 core
in vec2 vWorldPos;
layout(binding = 0) uniform sampler2D uTerrainTex;
layout(binding = 1) uniform sampler2DShadow uShadowMap;
layout(location = 0) uniform vec2 uMapSize;
layout(location = 2) uniform mat4 uLightViewProj;
layout(location = 3) uniform float uShadowStrength; // 0 for the minimap
layout(location = 4) uniform int uTheme;            // 0=Frontier, 1=Emerald, 2=Volcanic, 3=Alpine
out vec4 FragColor;

#include "shadow_sample.glsl"

vec4 sampleTile(ivec2 tc) {
  ivec2 clamped = clamp(tc, ivec2(0), ivec2(uMapSize) - ivec2(1));
  return texelFetch(uTerrainTex, clamped, 0);
}

// Top-down minimap terrain shader matching each MapTheme's biome palette.
void main() {
  ivec2 tc = ivec2(floor(vWorldPos));
  vec2 f = fract(vWorldPos);
  vec4 tile = sampleTile(tc);
  float kind = tile.r;
  float elev = tile.g;
  float vari = (tile.b - 0.5) * 0.04;

  vec3 col;
  if (kind > 0.75) {
    // Cliffs, rock ridges & forest islands
    if (uTheme == 1) col = vec3(0.11, 0.24, 0.09);
    else if (uTheme == 2) col = vec3(0.09, 0.08, 0.09);
    else if (uTheme == 3) col = vec3(0.12, 0.19, 0.21);
    else col = vec3(0.14, 0.12, 0.10);
    col += vec3(elev * 0.04) + vec3(vari * 0.5);
  } else if (kind > 0.38) {
    // Ramps and passes (128 / 255 ~= 0.50)
    if (uTheme == 1) col = vec3(0.45, 0.46, 0.38);
    else if (uTheme == 2) col = vec3(0.32, 0.24, 0.19);
    else if (uTheme == 3) col = vec3(0.48, 0.54, 0.60);
    else col = vec3(0.39, 0.34, 0.26);
    col += vec3(elev * 0.08) + vec3(vari);
  } else if (kind > 0.19) {
    // Water / Molten Lava / Glacial Fjord (64 / 255 ~= 0.25)
    if (uTheme == 2) col = vec3(0.86, 0.30, 0.06) + vec3(vari * 1.2);
    else if (uTheme == 3) col = vec3(0.18, 0.52, 0.68) + vec3(vari * 0.8);
    else col = vec3(0.16, 0.64, 0.82) + vec3(vari * 0.8);
  } else if (kind > 0.06) {
    // Armored Main Base Citadel (32 / 255 ~= 0.125)
    if (uTheme == 2) col = vec3(0.24, 0.22, 0.24);
    else if (uTheme == 3) col = vec3(0.36, 0.42, 0.48);
    else col = vec3(0.26, 0.30, 0.33);
    col += vec3(vari * 0.4);
  } else {
    // Open ground (low vs high ground)
    vec3 lowBase;
    vec3 highBase;
    if (uTheme == 1) {
      lowBase = vec3(0.34, 0.48, 0.26);
      highBase = vec3(0.46, 0.56, 0.34);
    } else if (uTheme == 2) {
      lowBase = vec3(0.24, 0.18, 0.15);
      highBase = vec3(0.38, 0.26, 0.18);
    } else if (uTheme == 3) {
      lowBase = vec3(0.62, 0.68, 0.74);
      highBase = vec3(0.74, 0.80, 0.86);
    } else {
      lowBase = vec3(0.24, 0.26, 0.19);
      highBase = vec3(0.42, 0.38, 0.30);
    }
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
