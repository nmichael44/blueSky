#version 460 core
in vec3 vWorldPos;
in vec3 vNormal;
in vec4 vWeights; // lowGround, highGround, ramp, cliff
in vec4 vMeta;    // talusProximity, ao, rampDirX (or propKind on props), rampDirY (or propTint on props)

layout(binding = 0) uniform sampler2D uFogTex;
layout(binding = 1) uniform sampler2DShadow uShadowMap;
layout(location = 0) uniform vec2 uMapSize;
layout(location = 2) uniform mat4 uLightViewProj;
layout(location = 4) uniform vec3 uEye;
layout(location = 5) uniform vec3 uTowardSun;
layout(location = 6) uniform int uFogEnabled;
layout(location = 7) uniform float uGridStrength;

out vec4 FragColor;

#include "fog_sample.glsl"
#include "shadow_sample.glsl"

// Match model.frag lighting space so terrain, cliffs, units, and buildings inhabit one cohesive world.
const vec3 SunColor = vec3(1.0, 0.93, 0.82) * 1.35;
const vec3 SkyColor = vec3(0.50, 0.62, 0.82) * 0.42;
const vec3 GroundColor = vec3(0.24, 0.20, 0.15) * 0.45;

// --- Fast deterministic procedural noise (zero texture lookups, zero tiling) ---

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

float fbm4(vec2 p) {
  float value = 0.0;
  float amp = 0.5;
  mat2 rot = mat2(0.80, -0.60, 0.60, 0.80);
  for (int i = 0; i < 4; i++) {
    value += amp * vnoise(p);
    p = rot * p * 2.04 + vec2(17.1, 31.7);
    amp *= 0.5;
  }
  return value;
}

// Fast ridged rock fracture noise (sharp crevices in [0..1], zero loops, C1-continuous)
float ridgedNoise(vec2 p) {
  float n1 = 1.0 - abs(vnoise(p) * 2.0 - 1.0);
  float n2 = 1.0 - abs(vnoise(p * 2.13 + vec2(19.7, 43.1)) * 2.0 - 1.0);
  float r = n1 * 0.68 + n2 * 0.32;
  return pow(clamp(r, 0.0, 1.0), 4.2);
}

// Mikkelsen screen-space bump mapping (sign-exact in both right- and left-handed spaces)
vec3 perturbNormal(vec3 N, vec3 pos, float height) {
  vec3 dPosX = dFdx(pos);
  vec3 dPosY = dFdy(pos);
  vec3 r1 = cross(dPosY, N);
  vec3 r2 = cross(N, dPosX);
  float det = dot(dPosX, r1);
  if (abs(det) < 1e-8) return N;
  float dHdx = dFdx(height);
  float dHdy = dFdy(height);
  vec3 surfGrad = sign(det) * (dHdx * r1 + dHdy * r2);
  return normalize(abs(det) * N - surfGrad);
}

vec3 tonemap(vec3 c) {
  return clamp(c * (2.51 * c + 0.03) / (c * (2.43 * c + 0.59) + 0.14), 0.0, 1.0);
}

void main() {
  vec3 geomN = normalize(vNormal);
  vec2 xy = vWorldPos.xy;
  float z = vWorldPos.z;
  float talus = clamp(vMeta.x, 0.0, 1.0);
  float bakedAo = clamp(vMeta.y, 0.35, 1.0);

  // Detect embedded 3D props (boulders = 1, highland scrub foliage = 2) on pure cliff vertices
  bool isProp = (vWeights.w > 0.99 && vMeta.z > 0.5);
  vec2 rampDir = isProp ? vec2(0.0) : vMeta.zw;
  float rampDirLen = length(rampDir);

  // Filter out high-frequency micro-bumps when zoomed far out to prevent pixel sparkle
  float pixelFootprint = max(length(fwidth(xy)), 0.002);
  float detailFade = smoothstep(0.32, 0.025, pixelFootprint);

  // Rich multi-scale procedural fields (macro biome zones, medium earth/grass clumps, fine pebble grain)
  float macroA = fbm4(xy * 0.052 + vec2(3.7, 9.2));
  float macroB = fbm4(xy * 0.105 + vec2(41.3, 19.8));
  float medNoise = fbm4(xy * 0.38 + vec2(7.1, 13.4));
  float tuftNoise = fbm4(xy * 1.15 + vec2(23.6, 5.9));
  float fineGrain = vnoise(xy * 3.1) * 0.60 + vnoise(xy * 7.8) * 0.40;
  float microCracks = ridgedNoise(xy * 0.85 + vec2(12.3, 6.7));

  vec3 albedo;
  float roughness;
  float bumpH;

  if (isProp) {
    float propTint = vMeta.w;
    if (vMeta.z > 1.5) {
      // Stylized low-poly frontier highland scrub / moss cluster
      vec3 deepLeaf = vec3(0.035, 0.072, 0.028);
      vec3 sunlitLeaf = vec3(0.085, 0.135, 0.044);
      vec3 oliveLeaf = vec3(0.095, 0.105, 0.042);
      albedo = mix(deepLeaf, sunlitLeaf, smoothstep(0.1, 0.9, geomN.z * 0.6 + fineGrain * 0.4));
      albedo = mix(albedo, oliveLeaf, clamp(propTint * 0.5 + 0.5, 0.0, 1.0) * 0.45);
      albedo *= 0.85 + 0.30 * fineGrain;
      roughness = 0.86;
      bumpH = fineGrain * 0.06 * detailFade;
    } else {
      // Angular canyon boulder (faceted low-poly rock with varied mineral tone)
      vec3 basaltBoulder = vec3(0.052, 0.050, 0.052);
      vec3 sandstoneBoulder = vec3(0.145, 0.112, 0.082);
      vec3 slateBoulder = vec3(0.095, 0.088, 0.080);
      float t = clamp(propTint * 0.5 + 0.5, 0.0, 1.0);
      albedo = mix(basaltBoulder, sandstoneBoulder, t);
      albedo = mix(albedo, slateBoulder, medNoise * 0.45);
      // Light dust & moss settling on upward-facing boulder facets
      float topCap = smoothstep(0.55, 0.88, geomN.z);
      albedo = mix(albedo, vec3(0.135, 0.118, 0.092), topCap * 0.35);
      albedo *= 0.84 + 0.30 * fineGrain;
      roughness = 0.91;
      bumpH = (fineGrain * 0.5 - microCracks * 0.4) * 0.05 * detailFade;
    }
  } else {
    // --- 1. Low Ground: Rich Frontier Valley (deep lush grass meadows, warm sienna earth, slate rock) ---
    vec3 siennaDirt = mix(vec3(0.108, 0.078, 0.048), vec3(0.158, 0.114, 0.070), medNoise);
    vec3 meadowGrass = mix(vec3(0.044, 0.082, 0.032), vec3(0.082, 0.122, 0.048), tuftNoise);
    vec3 dryTurf = vec3(0.096, 0.104, 0.048);
    vec3 slateBedrock = mix(vec3(0.064, 0.066, 0.070), vec3(0.102, 0.098, 0.094), fineGrain);

    float grassField = smoothstep(0.38, 0.64, macroA + (medNoise - 0.5) * 0.32) * (1.0 - talus * 0.82);
    float dryEdge = smoothstep(0.32, 0.52, macroA) * (1.0 - grassField);
    float bedrockField = smoothstep(0.54, 0.74, macroB + (tuftNoise - 0.5) * 0.22) * 0.75;

    vec3 lowAlbedo = mix(siennaDirt, dryTurf, dryEdge * 0.55);
    lowAlbedo = mix(lowAlbedo, meadowGrass, grassField);
    lowAlbedo = mix(lowAlbedo, slateBedrock, bedrockField);
    // Subtle sun-baked soil cracks in dry dirt areas & crisp pebble grain
    lowAlbedo *= mix(1.0, 0.78, microCracks * (1.0 - grassField) * 0.55);
    // Rocky scree & dark gravel spilling naturally from cliff bases
    float screePebbles = smoothstep(0.32, 0.74, fineGrain * 0.7 + tuftNoise * 0.3);
    vec3 talusRock = mix(vec3(0.054, 0.050, 0.046), vec3(0.118, 0.100, 0.080), screePebbles);
    lowAlbedo = mix(lowAlbedo, talusRock, talus * (0.52 + 0.38 * medNoise));
    lowAlbedo *= 0.86 + 0.28 * fineGrain;
    float lowRoughness = mix(0.94, 0.84, bedrockField);
    float lowBump = (tuftNoise * 0.48 + fineGrain * 0.38 - microCracks * 0.28 + talus * screePebbles * 0.72) * 0.075;

    // --- 2. High Ground: Sunlit Frontier Mesa Plateau (natural weathered sandstone, slate, and subtle scrub) ---
    // Distinctly warmer & lighter than the valley below so elevation reads instantly, with organic macro variety!
    vec3 plateauSandstone = mix(vec3(0.132, 0.112, 0.084), vec3(0.188, 0.156, 0.114), medNoise);
    vec3 weatheredLimestone = mix(vec3(0.152, 0.146, 0.132), vec3(0.114, 0.115, 0.112), tuftNoise);
    vec3 warmOchreBed = mix(vec3(0.165, 0.124, 0.078), vec3(0.128, 0.098, 0.066), fineGrain);
    vec3 highlandScrub = mix(vec3(0.064, 0.092, 0.042), vec3(0.102, 0.114, 0.056), fineGrain);

    float limestonePatch = smoothstep(0.38, 0.66, macroB + (medNoise - 0.5) * 0.28);
    float ochrePatch = smoothstep(0.54, 0.78, macroA * 0.65 + (1.0 - macroB) * 0.35);
    float scrubPatch = smoothstep(0.58, 0.76, macroA + (tuftNoise - 0.5) * 0.32) * (1.0 - talus * 0.72);
    vec3 highAlbedo = mix(plateauSandstone, weatheredLimestone, limestonePatch * 0.68);
    highAlbedo = mix(highAlbedo, warmOchreBed, ochrePatch * 0.42);
    highAlbedo = mix(highAlbedo, highlandScrub, scrubPatch * 0.48);
    // Natural geological bedrock fractures across exposed limestone slabs
    float plateauCrack = ridgedNoise(xy * 0.52 + vec2(31.2, 14.5));
    highAlbedo *= mix(1.0, 0.72, plateauCrack * (0.35 + 0.52 * limestonePatch));
    // Warm sunlit sandstone rim wear near plateau cliff drop-offs
    highAlbedo = mix(highAlbedo, vec3(0.195, 0.158, 0.110), talus * 0.42);
    highAlbedo *= 0.86 + 0.28 * fineGrain;
    float highRoughness = mix(0.88, 0.94, scrubPatch);
    float highBump = (-plateauCrack * 0.44 + tuftNoise * 0.38 + fineGrain * 0.34) * 0.068;

    // --- 3. Ramps: Fortified Industrial/Stone Slopes & Rugged Canyon Passes ---
    vec3 rampAlbedo;
    float rampRoughness = 0.76;
    float rampBump = 0.0;
    if (rampDirLen > 0.1) {
      vec2 upDir = rampDir / rampDirLen;
      vec2 acrossDir = vec2(-upDir.y, upDir.x);
      float along = dot(xy, upDir);
      float across = dot(xy, acrossDir);

      // Crisp reinforced concrete/stone traction ribs perpendicular to the climb direction (stay strictly on the slope)
      float ribMask = smoothstep(0.24, 0.60, vWeights.z);
      float ribPhase = fract(along * 2.8);
      float ribProfile = smoothstep(0.10, 0.28, ribPhase) * (1.0 - smoothstep(0.72, 0.90, ribPhase));
      float groove = (1.0 - ribProfile) * ribMask;
      float slabJoin = 1.0 - smoothstep(0.0, max(0.035, pixelFootprint * 0.8), abs(fract(across * 0.5) - 0.5));

      vec3 rampBase = vec3(0.145, 0.136, 0.118);
      vec3 rampCap = vec3(0.195, 0.180, 0.152);
      vec3 rampGroove = vec3(0.065, 0.060, 0.054);
      vec3 ribbed = mix(rampGroove, mix(rampBase, rampCap, ribProfile), 0.32 + 0.68 * ribProfile);
      rampAlbedo = mix(rampBase, ribbed, ribMask);
      // Warm blown dust & wheel wear along the ramp
      rampAlbedo = mix(rampAlbedo, vec3(0.155, 0.122, 0.082), medNoise * 0.34);
      rampAlbedo *= mix(1.0, 0.76, slabJoin * 0.55 * ribMask);
      rampAlbedo *= 0.90 + 0.20 * fineGrain;
      rampRoughness = mix(0.66, 0.90, groove * 0.65 + medNoise * 0.25);
      rampBump = ((ribProfile * 0.92 - slabJoin * 0.28) * ribMask + fineGrain * 0.18) * 0.085;
    } else {
      // Flat unbuildable canyon pass: worn dark flagstone & packed earth
      float crack = ridgedNoise(xy * 1.35 + vec2(5.2, 11.8));
      vec3 stoneA = vec3(0.128, 0.114, 0.092);
      vec3 stoneB = vec3(0.088, 0.085, 0.080);
      rampAlbedo = mix(stoneA, stoneB, medNoise) * (0.86 + 0.26 * fineGrain);
      rampAlbedo *= mix(1.0, 0.54, crack);
      rampRoughness = 0.88;
      rampBump = (-crack * 0.58 + fineGrain * 0.28) * 0.065;
    }

    // --- 4. Cliffs & Rock Ridges: Deeply Stratified Canyon Slate & Warm Rust-Sandstone ---
    float strataWarp = fbm4(xy * 0.36 + vec2(11.4, 5.2)) * 1.25;
    float strataCoord = z * 3.8 + strataWarp;
    float strataBandA = sin(strataCoord * 3.14159) * 0.5 + 0.5;
    float strataBandB = vnoise(vec2(strataCoord * 2.1, macroB * 4.5));

    vec3 darkBasalt = vec3(0.042, 0.040, 0.043);
    vec3 rustSandstone = vec3(0.148, 0.100, 0.064);
    vec3 weatheredSlate = vec3(0.088, 0.078, 0.068);
    vec3 cliffAlbedo = mix(darkBasalt, rustSandstone, smoothstep(0.18, 0.80, strataBandA));
    cliffAlbedo = mix(cliffAlbedo, weatheredSlate, strataBandB * 0.58);

    // Smooth C1-continuous triplanar rock crevices (zero 45-degree corner seams)
    float absNx = abs(geomN.x);
    float absNy = abs(geomN.y);
    float sideBlend = smoothstep(0.32, 0.68, absNx / max(absNx + absNy, 1e-4));
    float topMask = smoothstep(0.66, 0.92, geomN.z);
    float fracX = ridgedNoise(vec2(xy.y, z * 1.35) * 1.55 + vec2(strataWarp * 0.35));
    float fracY = ridgedNoise(vec2(xy.x, z * 1.35) * 1.55 + vec2(strataWarp * 0.35));
    float fracTop = ridgedNoise(xy * 1.25 + vec2(3.1, 8.7));
    float fracture = mix(mix(fracY, fracX, sideBlend), fracTop, topMask);

    cliffAlbedo *= mix(1.0, 0.34, fracture);
    // Weathered earthy rock cap & dark highland moss clinging to flat cliff tops/ledges
    vec3 ledgeEarth = mix(vec3(0.132, 0.110, 0.082), vec3(0.058, 0.088, 0.038), smoothstep(0.42, 0.68, macroA));
    cliffAlbedo = mix(cliffAlbedo, ledgeEarth, topMask * (0.42 + 0.34 * medNoise));
    // Crisp warm rim highlight catching the top edge of cliffs
    float rimEdge = smoothstep(0.85, 1.50, z) * smoothstep(0.32, 0.80, geomN.z) * (1.0 - topMask * 0.65);
    cliffAlbedo += vec3(0.030, 0.024, 0.016) * rimEdge;
    cliffAlbedo *= 0.86 + 0.28 * fineGrain;
    float cliffRoughness = mix(0.93, 0.84, topMask);
    float cliffBump = (strataBandA * 0.52 - fracture * 1.05 + fineGrain * 0.36) * 0.13;

    // --- Crisp material blending: steep walls AND ramp side retaining walls always show clean rock ---
    vec4 w = max(vWeights, vec4(0.0));
    float rampSideWall = 0.0;
    if (rampDirLen > 0.1) {
      vec2 upDir = rampDir / rampDirLen;
      vec2 acrossDir = vec2(-upDir.y, upDir.x);
      float sidewaysSlope = abs(dot(geomN.xy, acrossDir));
      rampSideWall = smoothstep(0.20, 0.46, sidewaysSlope);
    }
    float slopeRock = smoothstep(0.86, 0.62, geomN.z) * (1.0 - clamp(w.z * 1.35, 0.0, 1.0));
    float cliffW = max(max(smoothstep(0.22, 0.58, w.w), slopeRock), rampSideWall);
    float rem = max(1.0 - cliffW, 0.0);
    float nonCliffSum = max(w.x + w.y + w.z, 1e-4);
    float wLow = (w.x / nonCliffSum) * rem;
    float wHigh = (w.y / nonCliffSum) * rem;
    float wRamp = (w.z / nonCliffSum) * rem;

    albedo = lowAlbedo * wLow + highAlbedo * wHigh + rampAlbedo * wRamp + cliffAlbedo * cliffW;
    roughness = lowRoughness * wLow + highRoughness * wHigh + rampRoughness * wRamp + cliffRoughness * cliffW;
    bumpH = (lowBump * wLow + highBump * wHigh + rampBump * wRamp + cliffBump * cliffW) * detailFade;

    // Crisp anti-aliased build grid only when placing buildings (or if uGridStrength > 0)
    float buildableMask = wLow + wHigh;
    if (uGridStrength > 0.001 && buildableMask > 0.05) {
      vec2 f = fract(xy);
      vec2 gridDist = min(f, 1.0 - f);
      vec2 fw = max(fwidth(xy), vec2(0.001));
      vec2 gridLine = 1.0 - smoothstep(vec2(0.0), fw * 1.25, gridDist);
      float gridAlpha = max(gridLine.x, gridLine.y) * uGridStrength * buildableMask;
      albedo = mix(albedo, vec3(0.40, 0.54, 0.56), gridAlpha);
    }
  }

  // --- Linear PBR Sun + Hemisphere Ambient + 5x5 PCF Shadow Map (exact match with model.frag) ---
  vec3 N = perturbNormal(geomN, vWorldPos, bumpH);
  vec3 V = normalize(uEye - vWorldPos);
  vec3 L = uTowardSun;
  vec3 H = normalize(L + V);
  float NdotL = max(dot(N, L), 0.0);
  float NdotV = max(dot(N, V), 1e-3);
  float NdotH = max(dot(N, H), 0.0);

  vec3 F0 = vec3(0.032);
  float a2 = pow(roughness, 4.0);
  float denom = NdotH * NdotH * (a2 - 1.0) + 1.0;
  float k = (roughness + 1.0) * (roughness + 1.0) / 8.0;
  float visibility = 0.25 / ((NdotL * (1.0 - k) + k) * (NdotV * (1.0 - k) + k));
  vec3 fresnel = F0 + (1.0 - F0) * pow(1.0 - max(dot(V, H), 0.0), 5.0);
  vec3 specular = fresnel * (a2 / (denom * denom)) * visibility;

  // Slope-scaled normal offset prevents grazing shadow acne on steep cliff/ramp corners
  float shadowBias = mix(0.035, 0.115, 1.0 - NdotL);
  float sun = (NdotL > 0.0)
    ? sunVisibility(uShadowMap, uLightViewProj * vec4(vWorldPos + geomN * shadowBias, 1.0))
    : 0.0;
  vec3 ambient = mix(GroundColor, SkyColor, N.z * 0.5 + 0.5) * bakedAo;
  // Soft warm bounce fill on shaded cliff faces so rock strata remain legible in shadow
  vec3 bounce = vec3(0.055, 0.046, 0.036) * max(dot(N, vec3(-L.x, -L.y, 0.25)), 0.0) * bakedAo;

  vec3 linearColor = (albedo + specular) * SunColor * NdotL * sun + albedo * (ambient + bounce);

  // Subtle soft vignette darkening right at the outer map border
  vec2 edgeDist = min(xy, uMapSize - xy);
  float borderFade = smoothstep(0.0, 1.2, min(edgeDist.x, edgeDist.y));
  linearColor *= mix(0.64, 1.0, borderFade);

  vec3 shown = pow(tonemap(linearColor), vec3(1.0 / 2.2));
  if (uFogEnabled == 1) {
    shown = applyFog(shown, uFogTex, xy, uMapSize);
  }
  FragColor = vec4(shown, 1.0);
}
