#version 460 core
layout(location = 0) in vec3 aPosition;
layout(location = 1) in vec3 aNormal;
layout(location = 2) in vec4 aColor;    // rgb + team mask
layout(location = 3) in vec4 aMaterial; // metallic, roughness, emission, yaw weight
layout(location = 4) in vec4 iPlace;    // world x, y, z, scale
layout(location = 5) in vec4 iTeam;     // team rgb, opacity
layout(location = 6) in vec4 iPose;     // heading, unused, part yaw, built fraction

layout(location = 1) uniform mat4 uViewProj;
layout(location = 3) uniform vec3 uShape; // yaw pivot x, y, model height

out vec3 vWorld;
out vec3 vNormal;
out float vBuiltMargin; // how far below the construction line this point is, in tiles
flat out vec4 vColor;
flat out vec3 vMaterial;
flat out vec4 vTeam;

vec2 turn(vec2 v, float angle) {
  float c = cos(angle);
  float s = sin(angle);
  return vec2(v.x * c - v.y * s, v.x * s + v.y * c);
}

void main() {
  float partYaw = iPose.z * aMaterial.w;
  vec3 local = vec3(turn(aPosition.xy - uShape.xy, partYaw) + uShape.xy, aPosition.z);
  vWorld = iPlace.xyz + vec3(turn(local.xy, iPose.x), local.z) * iPlace.w;
  vNormal = vec3(turn(turn(aNormal.xy, partYaw), iPose.x), aNormal.z);
  vBuiltMargin = (iPose.w >= 1.0) ? 1.0 : iPose.w * uShape.z - aPosition.z;
  vColor = aColor;
  vMaterial = aMaterial.xyz;
  vTeam = iTeam;
  gl_Position = uViewProj * vec4(vWorld, 1.0);
}
