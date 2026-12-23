#version 460 core
in vec3 vWorld;
in vec3 vNormal;
in float vBuiltMargin;
flat in vec4 vColor;
flat in vec3 vMaterial;
flat in vec4 vTeam;

layout(binding = 0) uniform sampler2D uFogTex;
layout(binding = 1) uniform sampler2DShadow uShadowMap;
layout(location = 0) uniform vec2 uMapSize;
layout(location = 2) uniform mat4 uLightViewProj;
layout(location = 4) uniform vec3 uEye;
layout(location = 5) uniform vec3 uTowardSun;
layout(location = 6) uniform int uFogEnabled;

out vec4 FragColor;

#include "fog_sample.glsl"
#include "shadow_sample.glsl"

const vec3 SunColor = vec3(1.0, 0.93, 0.82) * 1.35;
const vec3 SkyColor = vec3(0.50, 0.62, 0.82) * 0.42;
const vec3 GroundColor = vec3(0.26, 0.24, 0.21) * 0.45;
const vec3 WeldColor = vec3(1.0, 0.62, 0.15);

// 4x4 ordered dither: see-through without blending or sorting
float ditherThreshold(ivec2 p) {
  const float bayer[16] = float[16](
    0.0, 8.0, 2.0, 10.0, 12.0, 4.0, 14.0, 6.0, 3.0, 11.0, 1.0, 9.0, 15.0, 7.0, 13.0, 5.0
  );
  return (bayer[(p.y & 3) * 4 + (p.x & 3)] + 0.5) / 16.0;
}

vec3 tonemap(vec3 c) {
  return clamp(c * (2.51 * c + 0.03) / (c * (2.43 * c + 0.59) + 0.14), 0.0, 1.0);
}

void main() {
  if (vBuiltMargin < 0.0) discard;
  if (vTeam.a < 1.0 && vTeam.a < ditherThreshold(ivec2(gl_FragCoord.xy))) discard;

  vec3 N = normalize(vNormal);
  vec3 V = normalize(uEye - vWorld);
  if (dot(N, V) < 0.0) N = -N;
  vec3 L = uTowardSun;
  vec3 H = normalize(L + V);
  float NdotL = max(dot(N, L), 0.0);
  float NdotV = max(dot(N, V), 1e-3);
  float NdotH = max(dot(N, H), 0.0);

  vec3 albedo = mix(vColor.rgb, vTeam.rgb, vColor.a);
  float metallic = vMaterial.x;
  float roughness = max(vMaterial.y, 0.15);
  vec3 F0 = mix(vec3(0.04), albedo, metallic);
  vec3 diffuse = albedo * (1.0 - metallic);

  // GGX sun highlight (already multiplied by pi, matching the diffuse term)
  float a2 = pow(roughness, 4.0);
  float denom = NdotH * NdotH * (a2 - 1.0) + 1.0;
  float k = (roughness + 1.0) * (roughness + 1.0) / 8.0;
  float visibility = 0.25 / ((NdotL * (1.0 - k) + k) * (NdotV * (1.0 - k) + k));
  vec3 fresnel = F0 + (1.0 - F0) * pow(1.0 - max(dot(V, H), 0.0), 5.0);
  vec3 highlight = fresnel * (a2 / (denom * denom)) * visibility;

  // Offsetting along the normal keeps surfaces from shadowing themselves
  float sun = (NdotL > 0.0) ? sunVisibility(uShadowMap, uLightViewProj * vec4(vWorld + N * 0.02, 1.0)) : 0.0;
  vec3 ambient = mix(GroundColor, SkyColor, N.z * 0.5 + 0.5);
  vec3 reflected = mix(GroundColor, SkyColor, reflect(-V, N).z * 0.5 + 0.5);

  vec3 color = (diffuse + highlight) * SunColor * NdotL * sun
    + diffuse * ambient
    + F0 * reflected * (1.0 - roughness * 0.6)
    + albedo * vMaterial.z;
  if (vBuiltMargin < 0.05) color = WeldColor * 3.0; // glowing edge where construction has got to

  vec3 shown = pow(tonemap(color), vec3(1.0 / 2.2));
  if (uFogEnabled == 1) shown = mix(shown, FogColor, fogAlpha(uFogTex, vWorld.xy, uMapSize));
  FragColor = vec4(shown, 1.0);
}
