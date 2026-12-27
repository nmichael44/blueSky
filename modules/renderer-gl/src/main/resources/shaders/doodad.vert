#version 460 core
layout(location = 0) in vec3 aPosition;
layout(location = 1) in vec3 aNormal;
layout(location = 2) in vec4 aColor;    // rgb + what it is: 2 leaf, 3 stone, otherwise neither
layout(location = 3) in vec4 aMaterial; // metallic, roughness, emission, unused
layout(location = 4) in vec4 iPlace;    // world x, y, z, scale
layout(location = 5) in vec4 iTint;     // rgb, unused
layout(location = 6) in vec4 iTurn;     // cos and sin of the heading, unused

layout(location = 1) uniform mat4 uViewProj;
layout(location = 3) uniform vec3 uShape; // unused, unused, model height
layout(location = 7) uniform float uTime;

out vec3 vWorld;
out vec3 vNormal;
out float vHeightShare;
flat out float vSnowCatch; // small plants are not snowed in
flat out vec4 vColor;
flat out vec3 vMaterial;
flat out vec3 vTint;

vec2 turn(vec2 v, vec2 r) {
  return vec2(v.x * r.x - v.y * r.y, v.x * r.y + v.y * r.x);
}

void main() {
  vWorld = iPlace.xyz + vec3(turn(aPosition.xy, iTurn.xy), aPosition.z) * iPlace.w;
  vHeightShare = clamp(aPosition.z / uShape.z, 0.0, 1.0);
  vSnowCatch = smoothstep(0.30, 0.50, uShape.z);
  if (aColor.a > 1.5 && aColor.a < 2.5) {
    // Leaves sway with slow gusts crossing the map, and flutter a little on their own
    float gust = sin(uTime * 1.1 + dot(iPlace.xy, vec2(0.31, 0.23)));
    float flutter = sin(uTime * 3.7 + dot(aPosition, vec3(9.0, 7.0, 5.0)) + iPlace.x);
    float reach = vHeightShare * uShape.z * iPlace.w;
    vWorld.xy += vec2(0.8, -0.6) * (gust * 0.022 + flutter * 0.007) * reach;
  }
  vNormal = vec3(turn(aNormal.xy, iTurn.xy), aNormal.z);
  vColor = aColor;
  vMaterial = aMaterial.xyz;
  vTint = iTint.rgb;
  gl_Position = uViewProj * vec4(vWorld, 1.0);
}
