#version 460 core
in vec3 vWorldPos;

layout(binding = 0) uniform sampler2D uFogTex;
layout(binding = 1) uniform sampler2DShadow uShadowMap;
layout(binding = 2) uniform sampler2D uHeightTex;
layout(location = 0) uniform vec2 uMapSize;
layout(location = 2) uniform mat4 uLightViewProj;
layout(location = 4) uniform vec3 uEye;
layout(location = 5) uniform vec3 uTowardSun;
layout(location = 6) uniform int uFogEnabled;
layout(location = 7) uniform float uTime;
layout(location = 8) uniform int uTheme;
layout(location = 9) uniform vec2 uHeightGridSize;

out vec4 FragColor;

#include "fog_sample.glsl"
#include "shadow_sample.glsl"

float hash21(vec2 p) {
  p = fract(p * vec2(123.34, 456.21));
  p += dot(p, p + 45.32);
  return fract(p.x * p.y);
}

float vnoise(vec2 p) {
  vec2 i = floor(p);
  vec2 f = fract(p);
  vec2 u = f * f * (3.0 - 2.0 * f);
  float a = hash21(i);
  float b = hash21(i + vec2(1.0, 0.0));
  float c = hash21(i + vec2(0.0, 1.0));
  float d = hash21(i + vec2(1.0, 1.0));
  return mix(mix(a, b, u.x), mix(c, d, u.x), u.y);
}

float fbm3(vec2 p) {
  float v = 0.0;
  float a = 0.5;
  mat2 rot = mat2(0.80, -0.60, 0.60, 0.80);
  for (int i = 0; i < 3; i++) {
    v += a * vnoise(p);
    p = rot * p * 2.05 + vec2(11.3, 27.1);
    a *= 0.5;
  }
  return v;
}

vec3 tonemap(vec3 c) {
  return clamp(c * (2.51 * c + 0.03) / (c * (2.43 * c + 0.59) + 0.14), 0.0, 1.0);
}

void main() {
  vec2 xy = vWorldPos.xy;
  vec2 uv = (xy * 2.0 + 0.5) / uHeightGridSize;
  float bedZ = texture(uHeightTex, uv).r;
  float rawDepth = vWorldPos.z - bedZ;
  if (rawDepth <= 0.001) discard;
  // Subtle organic shoreline contour variation so lake & lava banks curve smoothly
  float coastWarp = (fbm3(xy * 0.52 + vec2(4.7, 9.1)) - 0.5) * 0.11;
  float depth = rawDepth + coastWarp * smoothstep(0.0, 0.14, rawDepth);
  if (depth <= 0.002) discard;

  vec3 V = normalize(uEye - vWorldPos);
  vec3 L = uTowardSun;
  float sun = sunVisibility(uShadowMap, uLightViewProj * vec4(vWorldPos + vec3(0.0, 0.0, 0.04), 1.0));

  vec3 linearColor;
  float alpha = 1.0;

  if (uTheme == 2) {
    // === MOLTEN LAVA (VolcanicCaldera): glowing magma fissures beneath drifting dark basalt crust ===
    vec2 flowA = xy * 0.32 + vec2(uTime * 0.07, -uTime * 0.05);
    vec2 flowB = xy * 0.64 + vec2(-uTime * 0.05, uTime * 0.08);
    float swirl = fbm3(flowA) * 0.62 + fbm3(flowB) * 0.38;
    float crack = 1.0 - abs(vnoise(xy * 0.82 + vec2(swirl * 1.9, uTime * 0.11)) * 2.0 - 1.0);
    float magmaHeat = pow(clamp(crack, 0.0, 1.0), 2.5);
    float shoreHeat = smoothstep(0.28, 0.02, depth);

    vec3 crustDark = vec3(0.025, 0.018, 0.022);
    vec3 crimsonGlow = vec3(0.92, 0.11, 0.015);
    vec3 orangeMagma = vec3(1.65, 0.48, 0.035);
    vec3 whiteHot = vec3(2.45, 1.70, 0.48);

    vec3 lava = mix(crustDark, crimsonGlow, smoothstep(0.38, 0.64, swirl * 0.68 + magmaHeat * 0.58));
    lava = mix(lava, orangeMagma, smoothstep(0.56, 0.82, magmaHeat + shoreHeat * 0.32));
    lava = mix(lava, whiteHot, smoothstep(0.84, 0.97, magmaHeat));
    lava += vec3(0.95, 0.25, 0.02) * shoreHeat * 0.55;
    linearColor = lava;
    alpha = smoothstep(0.0, 0.08, depth);
  } else {
    // === CRYSTAL TURQUOISE WATER (EmeraldArchipelago) or GLACIAL FJORD WATER (AlpineFjord) ===
    float t = uTime * 0.45;
    vec2 w1 = xy * 0.55 + vec2(t * 0.42, t * 0.24);
    vec2 w2 = xy * 0.95 + vec2(-t * 0.30, t * 0.38);
    float n1 = fbm3(w1);
    float n2 = fbm3(w2);
    float wave = n1 * 0.6 + n2 * 0.4;

    // Perturbed water normal for sky reflection & sparkling sun specular
    float eps = 0.08;
    float nx = (vnoise(w1 + vec2(eps, 0.0)) - vnoise(w1 - vec2(eps, 0.0)))
      + 0.5 * (vnoise(w2 + vec2(eps, 0.0)) - vnoise(w2 - vec2(eps, 0.0)));
    float ny = (vnoise(w1 + vec2(0.0, eps)) - vnoise(w1 - vec2(0.0, eps)))
      + 0.5 * (vnoise(w2 + vec2(0.0, eps)) - vnoise(w2 - vec2(0.0, eps)));
    vec3 N = normalize(vec3(-nx * 0.28, -ny * 0.28, 1.0));
    vec3 H = normalize(L + V);
    float fresnel = 0.04 + 0.96 * pow(1.0 - max(dot(N, V), 0.0), 4.0);
    float spec = pow(max(dot(N, H), 0.0), 96.0) * 1.45 * sun;

    // Caustic shimmer in translucent shallows
    float causticA = 1.0 - abs(vnoise(xy * 1.45 + vec2(t * 0.55, -t * 0.32)) * 2.0 - 1.0);
    float causticB = 1.0 - abs(vnoise(xy * 1.95 + vec2(-t * 0.40, t * 0.50)) * 2.0 - 1.0);
    float caustics = pow(causticA * causticB, 2.2) * smoothstep(0.65, 0.05, depth) * sun;

    vec3 shallowCol = (uTheme == 3) ? vec3(0.10, 0.38, 0.48) : vec3(0.08, 0.46, 0.58);
    vec3 midCol = (uTheme == 3) ? vec3(0.035, 0.19, 0.32) : vec3(0.025, 0.25, 0.42);
    vec3 deepCol = (uTheme == 3) ? vec3(0.015, 0.075, 0.16) : vec3(0.014, 0.105, 0.24);
    vec3 skyReflect = (uTheme == 3) ? vec3(0.42, 0.56, 0.72) : vec3(0.32, 0.58, 0.78);

    vec3 waterCol = mix(shallowCol, midCol, smoothstep(0.08, 0.42, depth));
    waterCol = mix(waterCol, deepCol, smoothstep(0.42, 0.95, depth));
    waterCol *= 0.88 + 0.24 * wave;
    waterCol += vec3(0.18, 0.42, 0.48) * caustics * 0.95;

    // Animated lacy white shoreline foam / icy shore rim
    float foamWave = sin(depth * 26.0 - uTime * 2.4 + wave * 5.0) * 0.5 + 0.5;
    float shoreFoam = smoothstep(0.20, 0.02, depth) * (0.55 + 0.45 * foamWave);
    vec3 foamCol = (uTheme == 3) ? vec3(0.55, 0.68, 0.76) : vec3(0.62, 0.76, 0.80);

    float lightFactor = mix(0.48, 1.15, sun);
    linearColor = mix(waterCol, skyReflect, fresnel * 0.55) * lightFactor + vec3(1.0, 0.95, 0.84) * spec;
    linearColor = mix(linearColor, foamCol * mix(0.65, 1.05, sun), shoreFoam * 0.78);
    alpha = clamp(smoothstep(0.0, 0.12, depth) * 0.86 + shoreFoam * 0.25 + fresnel * 0.25, 0.0, 0.96);
  }

  vec3 shown = pow(tonemap(linearColor), vec3(1.0 / 2.2));
  if (uFogEnabled == 1) {
    shown = applyFog(shown, uFogTex, xy, uMapSize);
  }
  FragColor = vec4(shown, alpha);
}
