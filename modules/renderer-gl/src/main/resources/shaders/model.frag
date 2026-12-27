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
layout(location = 8) uniform int uTheme; // 0=Frontier, 1=Emerald, 2=Volcanic, 3=Alpine

out vec4 FragColor;

#include "fog_sample.glsl"
#include "shadow_sample.glsl"
#include "sunlight.glsl"

const vec3 WeldColor = vec3(1.0, 0.62, 0.15);

// 4x4 ordered dither: see-through without blending or sorting
float ditherThreshold(ivec2 p) {
  const float bayer[16] = float[16](
    0.0, 8.0, 2.0, 10.0, 12.0, 4.0, 14.0, 6.0, 3.0, 11.0, 1.0, 9.0, 15.0, 7.0, 13.0, 5.0
  );
  return (bayer[(p.y & 3) * 4 + (p.x & 3)] + 0.5) / 16.0;
}

void main() {
  if (vBuiltMargin < 0.0) discard;
  if (vTeam.a < 1.0 && vTeam.a < ditherThreshold(ivec2(gl_FragCoord.xy))) discard;

  vec3 N = normalize(vNormal);
  vec3 V = normalize(uEye - vWorld);
  if (dot(N, V) < 0.0) N = -N;
  vec3 L = uTowardSun;

  vec3 albedo = mix(vColor.rgb, vTeam.rgb, vColor.a);

  // Offsetting along the normal keeps surfaces from shadowing themselves
  float sun = (dot(N, L) > 0.0) ? sunVisibility(uShadowMap, uLightViewProj * vec4(vWorld + N * 0.02, 1.0)) : 0.0;

  vec3 color = litSurface(albedo, vMaterial.y, vMaterial.x, N, V, L, sun, 1.0, uTheme) + albedo * vMaterial.z;
  if (vBuiltMargin < 0.05) color = WeldColor * 3.0; // glowing edge where construction has got to

  vec3 shown = pow(tonemap(color), vec3(1.0 / 2.2));
  if (uFogEnabled == 1) shown = applyFog(shown, uFogTex, vWorld.xy, uMapSize);
  FragColor = vec4(shown, 1.0);
}
