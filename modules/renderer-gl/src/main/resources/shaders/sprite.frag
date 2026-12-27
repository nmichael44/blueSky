#version 460 core
in vec2 vLocal;
in vec4 vColor;
in vec4 vParams;
flat in vec2 vHalfSize;
out vec4 FragColor;

#include "sprite_shape.glsl"

void main() {
  vec4 outColor = evalSpriteShape(vLocal, vColor, vParams, vHalfSize);
  if (outColor.a <= 0.0) discard;
  FragColor = outColor;
}
