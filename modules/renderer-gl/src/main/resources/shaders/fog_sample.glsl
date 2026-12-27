// Smoothed Fog of War visibility and SC2-style shroud desaturation/darkening.
float fogVisibility(sampler2D fogTex, vec2 worldPos, vec2 mapSize) {
  vec2 uv = worldPos / mapSize;
  vec2 texel = 0.65 / mapSize;
  float c = texture(fogTex, uv).r * 0.28;
  float e = (
    texture(fogTex, uv + vec2(texel.x, 0.0)).r +
    texture(fogTex, uv - vec2(texel.x, 0.0)).r +
    texture(fogTex, uv + vec2(0.0, texel.y)).r +
    texture(fogTex, uv - vec2(0.0, texel.y)).r
  ) * 0.12;
  float d = (
    texture(fogTex, uv + vec2(texel.x, texel.y)).r +
    texture(fogTex, uv + vec2(-texel.x, texel.y)).r +
    texture(fogTex, uv + vec2(texel.x, -texel.y)).r +
    texture(fogTex, uv + vec2(-texel.x, -texel.y)).r
  ) * 0.06;
  return clamp(c + e + d, 0.0, 1.0);
}

// Legacy flat overlay alpha (used by the top-down GPU minimap): 0.92 unexplored, 0.52 shroud, 0.0 visible.
float fogAlpha(sampler2D fogTex, vec2 worldPos, vec2 mapSize) {
  float vis = fogVisibility(fogTex, worldPos, mapSize);
  return (vis < 0.5) ? mix(0.92, 0.52, vis * 2.0) : mix(0.52, 0.0, (vis - 0.5) * 2.0);
}

const vec3 FogColor = vec3(0.02, 0.026, 0.038);
const vec3 ShroudTint = vec3(0.014, 0.022, 0.040);

// Applies projected Fog of War to a display-space (gamma) color: shroud desaturates & dims, unexplored turns black.
vec3 applyFog(vec3 color, sampler2D fogTex, vec2 worldPos, vec2 mapSize) {
  float vis = fogVisibility(fogTex, worldPos, mapSize);
  if (vis >= 0.995) return color;
  float luma = dot(color, vec3(0.299, 0.587, 0.114));
  vec3 shrouded = mix(vec3(luma), color, 0.42) * 0.44 + ShroudTint;
  if (vis >= 0.5) {
    return mix(shrouded, color, smoothstep(0.5, 0.98, vis));
  }
  return mix(FogColor, shrouded, smoothstep(0.02, 0.5, vis));
}
