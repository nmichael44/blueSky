#version 460 core
layout(location = 0) in vec3 aPos;
layout(location = 1) in vec3 aNormal;
layout(location = 2) in vec4 aWeights; // lowGround, highGround, ramp, cliff
layout(location = 3) in vec4 aMeta;    // talusProximity, ao, rampDirX, rampDirY

layout(location = 1) uniform mat4 uViewProj;

out vec3 vWorldPos;
out vec3 vNormal;
out vec4 vWeights;
out vec4 vMeta;

void main() {
  vWorldPos = aPos;
  vNormal = aNormal;
  vWeights = aWeights;
  vMeta = aMeta;
  gl_Position = uViewProj * vec4(aPos, 1.0);
}
