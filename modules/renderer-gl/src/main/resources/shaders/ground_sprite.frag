#version 460 core
in vec2 vLocal;
in vec4 vColor;
in vec4 vParams;
flat in vec2 vHalfSize;
in vec2 vWorldXY;

layout(binding = 1) uniform sampler2D uFogTex;
layout(location = 0) uniform vec2 uMapSize;
layout(location = 6) uniform int uFogEnabled;

out vec4 FragColor;

#include "fog_sample.glsl"
#include "sprite_shape.glsl"

void main() {
  vec4 outColor = evalSpriteShape(vLocal, vColor, vParams, vHalfSize);
  if (outColor.a <= 0.0) discard;
  if (uFogEnabled == 1) {
    // Dim ground markings softly over shroud and unexplored terrain so they blend naturally with dark fog
    // while keeping player-issued scout order lines and waypoints legible.
    float vis = fogVisibility(uFogTex, vWorldXY, uMapSize);
    float dim = (vis < 0.5) ? mix(0.38, 0.68, vis * 2.0) : mix(0.68, 1.0, (vis - 0.5) * 2.0);
    outColor.rgb *= dim;
    outColor.a *= mix(0.60, 1.0, vis);
  }
  FragColor = outColor;
}
