// Smoothed Fog of War darkness at a world position: 0.92 unexplored, 0.52 shroud, 0.0 visible.
float fogAlpha(sampler2D fogTex, vec2 worldPos, vec2 mapSize) {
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
  float vis = clamp(c + e + d, 0.0, 1.0);
  return (vis < 0.5) ? mix(0.92, 0.52, vis * 2.0) : mix(0.52, 0.0, (vis - 0.5) * 2.0);
}

const vec3 FogColor = vec3(0.03, 0.04, 0.06);
