#version 460 core
layout(location = 0) in vec2 aUnitPos;

layout(location = 0) uniform vec2 uMapSize;
layout(location = 1) uniform mat4 uViewProj;
layout(location = 3) uniform float uWaterLevel;

out vec3 vWorldPos;

void main() {
  vec2 worldXY = (aUnitPos * 0.5 + 0.5) * uMapSize;
  vWorldPos = vec3(worldXY, uWaterLevel);
  gl_Position = uViewProj * vec4(vWorldPos, 1.0);
}
