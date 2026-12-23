#version 460 core
layout(location = 0) in vec2 aUnitPos;
layout(location = 1) in vec4 aRect;
layout(location = 2) in vec4 aColor;
layout(location = 3) in vec4 aParams;

// World batches use the camera matrix, screen-space batches a plain pixel-to-clip matrix.
layout(location = 1) uniform mat4 uViewProj;

out vec2 vLocal;
out vec4 vColor;
out vec4 vParams;
flat out vec2 vHalfSize; // constant per instance: no interpolation needed

void main() {
  vLocal = aUnitPos;
  vColor = aColor;
  vParams = aParams;
  vHalfSize = aRect.zw;

  float angle = aParams.x;
  float c = cos(angle);
  float s = sin(angle);
  vec2 scaled = aUnitPos * aRect.zw;
  vec2 rotated = vec2(scaled.x * c - scaled.y * s, scaled.x * s + scaled.y * c);
  gl_Position = uViewProj * vec4(aRect.xy + rotated, 0.0, 1.0);
}
