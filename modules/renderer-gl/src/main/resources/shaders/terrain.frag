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

void main() {
  ivec2 tc = ivec2(floor(vWorldPos));
  vec2 f = fract(vWorldPos);
  vec4 tile = sampleTile(tc);
  float kind = tile.r;
  float elev = tile.g;
  float vari = (tile.b - 0.5) * 0.04;
  float checker = mod(float(tc.x + tc.y), 2.0);

  vec3 col;
  if (kind > 0.75) {
    // Armored wall / cliff barrier
    col = vec3(0.09, 0.11, 0.15) + vec3(vari * 0.5);
    float border = max(abs(f.x - 0.5), abs(f.y - 0.5));
    if (border > 0.38) {
      col += vec3(0.05, 0.06, 0.08);
    }
    if (f.y < 0.12) col += vec3(0.10, 0.12, 0.15);
    if (f.y > 0.88) col *= 0.55;
  } else if (kind > 0.25) {
    // Ramp / unbuildable slope with traction stripes
    vec3 baseRamp = vec3(0.25, 0.23, 0.19) + vec3(elev * 0.08) + vec3(vari);
    float stripe = smoothstep(0.40, 0.52, abs(fract((f.x + f.y) * 3.0) - 0.5));
    col = mix(baseRamp, baseRamp + vec3(0.10, 0.09, 0.06), stripe * 0.45);
  } else {
    // Walkable ground with crisp high-ground elevation palette
    vec3 lowBase = mix(vec3(0.13, 0.16, 0.20), vec3(0.145, 0.18, 0.225), checker);
    vec3 highBase = mix(vec3(0.20, 0.245, 0.31), vec3(0.22, 0.27, 0.34), checker);
    col = mix(lowBase, highBase, clamp(elev * 1.8, 0.0, 1.0)) + vec3(vari);
  }

  // Subtle directional cliff/wall drop shadow from north & west higher neighbors
  vec4 northTile = sampleTile(tc + ivec2(0, -1));
  vec4 westTile = sampleTile(tc + ivec2(-1, 0));
  float northHigher = step(0.2, northTile.g - elev) + step(0.75, northTile.r) * step(kind, 0.75);
  float westHigher = step(0.2, westTile.g - elev) + step(0.75, westTile.r) * step(kind, 0.75);
  if (northHigher > 0.5) {
    col *= mix(0.62, 1.0, smoothstep(0.0, 0.28, f.y));
  }
  if (westHigher > 0.5) {
    col *= mix(0.70, 1.0, smoothstep(0.0, 0.24, f.x));
  }

  // Subtle anti-aliased tactical grid
  vec2 gridDist = min(f, 1.0 - f);
  vec2 fw = max(fwidth(vWorldPos), vec2(0.001));
  vec2 gridLine = 1.0 - smoothstep(vec2(0.0), fw * 1.25, gridDist);
  float gridAlpha = max(gridLine.x, gridLine.y) * 0.14;
  col = mix(col, vec3(0.32, 0.40, 0.52), gridAlpha);

  if (uShadowStrength > 0.0) {
    float sun = sunVisibility(uShadowMap, uLightViewProj * vec4(vWorldPos, 0.0, 1.0));
    col *= mix(1.0 - uShadowStrength, 1.0, sun);
  }

  FragColor = vec4(col, 1.0);
}
