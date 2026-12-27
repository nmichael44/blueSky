#version 460 core
layout(location = 0) in vec3 aPos;
layout(location = 1) in vec3 aNormal;
layout(location = 2) in vec4 aWeights; // low ground, high ground and its cliffs, ramp, natural ridge
layout(location = 3) in vec4 aEdges;   // distances to cliff foot, water, ramp border and main base (see TerrainMesh)
layout(location = 4) in vec4 aCover;   // ambient occlusion, main base mask, vegetation, paving

layout(location = 1) uniform mat4 uViewProj;

out vec3 vWorldPos;
out vec3 vNormal;
out vec4 vWeights;
out vec4 vEdges;
out vec4 vCover;

void main() {
  vWorldPos = aPos;
  vNormal = aNormal;
  vWeights = aWeights;
  vEdges = aEdges;
  vCover = aCover;
  gl_Position = uViewProj * vec4(aPos, 1.0);
}
