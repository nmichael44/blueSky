#version 460 core
layout(location = 0) in vec3 aPosition;
layout(location = 1) in vec3 aNormal;
layout(location = 2) in vec4 aColor;    // rgb + team mask
layout(location = 3) in vec4 aMaterial; // metallic, roughness, emission, yaw weight
layout(location = 4) in vec4 iPlace;    // world x, y, z, scale
layout(location = 5) in vec4 iTeam;     // team rgb, opacity
layout(location = 6) in vec4 iTurn;     // cos and sin of the heading, cos and sin of the part yaw
layout(location = 7) in vec4 iBuild;    // built fraction, unused

layout(location = 1) uniform mat4 uViewProj;
layout(location = 3) uniform vec3 uShape; // yaw pivot x, y, model height

out vec3 vWorld;
out vec3 vNormal;
out float vBuiltMargin; // how far below the construction line this point is, in tiles
flat out vec4 vColor;
flat out vec3 vMaterial;
flat out vec4 vTeam;

// Rotates v by an angle given as (cos, sin)
vec2 turn(vec2 v, vec2 r) {
  return vec2(v.x * r.x - v.y * r.y, v.x * r.y + v.y * r.x);
}

void main() {
  vec2 heading = iTurn.xy;
  vec2 partYaw = mix(vec2(1.0, 0.0), iTurn.zw, aMaterial.w); // the weight is 0 or 1: the part turns or it does not
  vec3 local = vec3(turn(aPosition.xy - uShape.xy, partYaw) + uShape.xy, aPosition.z);
  vWorld = iPlace.xyz + vec3(turn(local.xy, heading), local.z) * iPlace.w;
  vNormal = vec3(turn(turn(aNormal.xy, partYaw), heading), aNormal.z);
  vBuiltMargin = (iBuild.x >= 1.0) ? 1.0 : iBuild.x * uShape.z - aPosition.z;
  vColor = aColor;
  vMaterial = aMaterial.xyz;
  vTeam = iTeam;
  gl_Position = uViewProj * vec4(vWorld, 1.0);
}
