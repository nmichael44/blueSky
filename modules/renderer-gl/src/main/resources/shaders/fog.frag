#version 460 core
in vec2 vWorldPos;
layout(binding = 0) uniform sampler2D uFogTex;
layout(location = 0) uniform vec2 uMapSize;
out vec4 FragColor;

#include "fog_sample.glsl"

void main() {
  float alpha = fogAlpha(uFogTex, vWorldPos, uMapSize);
  if (alpha <= 0.004) discard;
  FragColor = vec4(FogColor, alpha);
}
