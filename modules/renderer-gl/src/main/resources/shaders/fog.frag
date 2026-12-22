#version 460 core
in vec2 vWorldPos;
layout(binding = 0) uniform sampler2D uFogTex;
layout(location = 0) uniform vec2 uMapSize;
out vec4 FragColor;

void main() {
  vec2 uv = vWorldPos / uMapSize;
  vec2 texel = 0.65 / uMapSize;
  float c = texture(uFogTex, uv).r * 0.28;
  float e = (
    texture(uFogTex, uv + vec2(texel.x, 0.0)).r +
    texture(uFogTex, uv - vec2(texel.x, 0.0)).r +
    texture(uFogTex, uv + vec2(0.0, texel.y)).r +
    texture(uFogTex, uv - vec2(0.0, texel.y)).r
  ) * 0.12;
  float d = (
    texture(uFogTex, uv + vec2(texel.x, texel.y)).r +
    texture(uFogTex, uv + vec2(-texel.x, texel.y)).r +
    texture(uFogTex, uv + vec2(texel.x, -texel.y)).r +
    texture(uFogTex, uv + vec2(-texel.x, -texel.y)).r
  ) * 0.06;
  float vis = clamp(c + e + d, 0.0, 1.0);

  // 0.0 = Unexplored (0.92 alpha), 0.5 = Shroud (0.52 alpha), 1.0 = Visible (0.0 alpha)
  float alpha = (vis < 0.5)
    ? mix(0.92, 0.52, vis * 2.0)
    : mix(0.52, 0.0, (vis - 0.5) * 2.0);
  if (alpha <= 0.004) discard;
  FragColor = vec4(0.03, 0.04, 0.06, alpha);
}
