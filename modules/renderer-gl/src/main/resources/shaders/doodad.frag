#version 460 core
in vec3 vWorld;
in vec3 vNormal;
in float vHeightShare;
flat in float vSnowCatch;
flat in vec4 vColor;
flat in vec3 vMaterial;
flat in vec3 vTint;

layout(binding = 0) uniform sampler2D uFogTex;
layout(binding = 1) uniform sampler2DShadow uShadowMap;
layout(location = 0) uniform vec2 uMapSize;
layout(location = 2) uniform mat4 uLightViewProj;
layout(location = 4) uniform vec3 uEye;
layout(location = 5) uniform vec3 uTowardSun;
layout(location = 6) uniform int uFogEnabled;
layout(location = 8) uniform int uTheme; // 0=Frontier, 1=Emerald, 2=Volcanic, 3=Alpine

out vec4 FragColor;

#include "fog_sample.glsl"
#include "shadow_sample.glsl"
#include "sunlight.glsl"
#include "noise.glsl"

const vec3 SnowColor = vec3(0.70, 0.76, 0.84);
const vec3 MossColor = vec3(0.070, 0.135, 0.028);

void main() {
  bool leaf = vColor.a > 1.5 && vColor.a < 2.5;
  bool stone = vColor.a > 2.5;
  vec3 N = normalize(vNormal);
  vec3 V = normalize(uEye - vWorld);
  if (!leaf && dot(N, V) < 0.0) N = -N;

  vec3 albedo = (leaf || stone) ? vColor.rgb * vTint : vColor.rgb;
  float roughness = vMaterial.y;
  float grain = vnoise(vWorld.xy * 5.0 + vWorld.z * 7.0) * 0.6 + vnoise(vWorld.xy * 13.0 - vWorld.z * 17.0) * 0.4;
  if (stone) albedo *= 0.72 + 0.56 * grain;

  if (uTheme == 3) {
    float snow = smoothstep(0.50, 0.78, N.z + (grain - 0.5) * 0.45) * (leaf ? 0.88 * vSnowCatch : 0.95);
    if (leaf) snow *= smoothstep(0.05, 0.35, vHeightShare);
    if (vMaterial.z < 0.05) albedo = mix(albedo, SnowColor, snow);
  } else if (uTheme == 1 && stone) {
    albedo = mix(albedo, MossColor, smoothstep(0.62, 0.92, N.z + (grain - 0.5) * 0.5) * 0.75);
  }

  vec3 L = uTowardSun;
  float sun = sunVisibility(uShadowMap, uLightViewProj * vec4(vWorld + N * 0.03, 1.0));
  // Nothing under a crown or at the foot of a rock sees much of the sky
  float ao = leaf ? mix(0.42, 1.0, smoothstep(0.0, 0.85, vHeightShare) * (0.7 + 0.3 * N.z))
    : mix(0.60, 1.0, smoothstep(0.0, 0.22, vHeightShare));

  vec3 color;
  if (leaf) {
    // Leaves let light through, so a crown is never hard black on the far side
    float wrapped = max((dot(N, L) + 0.35) / 1.35, 0.0);
    float through = pow(max(dot(-V, L), 0.0), 3.0) * 0.6;
    color = albedo * SunColors[uTheme] * (wrapped + through) * mix(0.10, 1.0, sun) * mix(0.62, 1.0, ao)
      + albedo * ambientLight(N, uTheme) * ao * 1.15;
  } else {
    color = litSurface(albedo, roughness, vMaterial.x, N, V, L, dot(N, L) > 0.0 ? sun : 0.0, ao, uTheme);
  }
  vec3 glow = (uTheme == 2) ? vec3(1.0, 0.20, 0.03) : vColor.rgb; // everything burns on volcanic maps
  color += glow * vMaterial.z;

  vec3 shown = pow(tonemap(color), vec3(1.0 / 2.2));
  if (uFogEnabled == 1) shown = applyFog(shown, uFogTex, vWorld.xy, uMapSize);
  FragColor = vec4(shown, 1.0);
}
