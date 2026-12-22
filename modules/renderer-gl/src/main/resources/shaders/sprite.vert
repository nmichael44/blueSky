#version 460 core
layout(location = 0) in vec2 aUnitPos;
layout(location = 1) in vec4 aRect;
layout(location = 2) in vec4 aColor;
layout(location = 3) in vec4 aParams;

layout(location = 1) uniform vec4 uCamera;
layout(location = 2) uniform vec2 uViewport;
layout(location = 3) uniform int uScreenSpace;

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
  vec2 pos = aRect.xy + rotated;

  vec2 screenPx = (uScreenSpace == 1) ? pos : (pos - uCamera.xy) * uCamera.z;
  vec2 ndc = vec2(
    (screenPx.x / uViewport.x) * 2.0 - 1.0,
    1.0 - (screenPx.y / uViewport.y) * 2.0
  );
  gl_Position = vec4(ndc, 0.0, 1.0);
}
