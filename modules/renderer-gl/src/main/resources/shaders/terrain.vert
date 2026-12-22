#version 460 core
layout(location = 0) in vec2 aUnitPos;

// Explicit uniform locations shared by every program (see GlBattlefieldRenderer uniform constants).
layout(location = 0) uniform vec2 uMapSize;
layout(location = 1) uniform vec4 uCamera;
layout(location = 2) uniform vec2 uViewport;

out vec2 vWorldPos;

void main() {
  vec2 worldPos = (aUnitPos * 0.5 + 0.5) * uMapSize;
  vWorldPos = worldPos;
  vec2 screenPx = (worldPos - uCamera.xy) * uCamera.z;
  vec2 ndc = vec2(
    (screenPx.x / uViewport.x) * 2.0 - 1.0,
    1.0 - (screenPx.y / uViewport.y) * 2.0
  );
  gl_Position = vec4(ndc, 0.0, 1.0);
}
