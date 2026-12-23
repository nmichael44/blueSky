#version 460 core
layout(location = 0) in vec2 aUnitPos;

// Explicit uniform locations shared by every program (see GlBattlefieldRenderer uniform constants).
layout(location = 0) uniform vec2 uMapSize;
layout(location = 1) uniform mat4 uViewProj;

out vec2 vWorldPos;

void main() {
  vWorldPos = (aUnitPos * 0.5 + 0.5) * uMapSize;
  gl_Position = uViewProj * vec4(vWorldPos, 0.0, 1.0);
}
