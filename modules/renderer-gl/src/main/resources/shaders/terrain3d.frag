#version 460 core
in vec3 vWorldPos;
in vec3 vNormal;
in vec4 vWeights; // lowGround, highGround, ramp, cliff
in vec4 vMeta;    // talus, ao, shore|propKind, citadel|propTint

layout(binding = 0) uniform sampler2D uFogTex;
layout(binding = 1) uniform sampler2DShadow uShadowMap;
layout(location = 0) uniform vec2 uMapSize;
layout(location = 2) uniform mat4 uLightViewProj;
layout(location = 4) uniform vec3 uEye;
layout(location = 5) uniform vec3 uTowardSun;
layout(location = 6) uniform int uFogEnabled;
layout(location = 7) uniform float uGridStrength;
layout(location = 8) uniform int uTheme; // 0=Frontier, 1=Emerald, 2=Volcanic, 3=Alpine

out vec4 FragColor;

#include "fog_sample.glsl"
#include "shadow_sample.glsl"

const vec3 SunColor = vec3(1.0, 0.94, 0.84) * 1.38;
const vec3 SkyColor = vec3(0.50, 0.64, 0.86) * 0.44;
const vec3 GroundColor = vec3(0.24, 0.21, 0.17) * 0.45;

// --- Fast deterministic procedural noise & hex pattern ---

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

float ridgedNoise(vec2 p) {
  mat2 rotA = mat2(0.80, -0.60, 0.60, 0.80);
  mat2 rotB = mat2(-0.48, 0.88, -0.88, -0.48);
  vec2 warp = vec2(vnoise(p * 0.55 + vec2(3.1, 7.4)), vnoise(p * 0.55 + vec2(17.2, 5.8))) - 0.5;
  vec2 q = rotA * p + warp * 0.85;
  float n1 = 1.0 - abs(vnoise(q) * 2.0 - 1.0);
  float n2 = 1.0 - abs(vnoise(rotB * q * 2.13 + vec2(19.7, 43.1)) * 2.0 - 1.0);
  float r = n1 * 0.68 + n2 * 0.32;
  return pow(clamp(r, 0.0, 1.0), 4.0);
}

// Distance to nearest hexagonal panel seam (returns x = edge distance [0..0.5], y = per-cell hash [0..1])
vec2 hexPattern(vec2 p) {
  vec2 r = vec2(1.0, 1.7320508);
  vec2 h = r * 0.5;
  vec2 a = mod(p, r) - h;
  vec2 b = mod(p - h, r) - h;
  vec2 gv = (dot(a, a) < dot(b, b)) ? a : b;
  vec2 id = p - gv;
  vec2 ag = abs(gv);
  float d = max(dot(ag, normalize(vec2(1.0, 1.7320508))), ag.x);
  return vec2(0.5 - d, hash21(floor(id * 2.0 + 0.5)));
}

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

  bool isProp = (vWeights.w > 0.99 && vMeta.z >= 0.9);
  float shore = (!isProp) ? clamp(vMeta.z, 0.0, 1.0) : 0.0;
  float citadel = (!isProp) ? clamp(vMeta.w, 0.0, 1.0) : 0.0;

  float pixelFootprint = max(length(fwidth(xy)), 0.002);
  float detailFade = smoothstep(0.32, 0.025, pixelFootprint);

  float macroA = fbm4(xy * 0.048 + vec2(3.7, 9.2));
  float macroB = fbm4(xy * 0.098 + vec2(41.3, 19.8));
  float medNoise = fbm4(xy * 0.36 + vec2(7.1, 13.4));
  float tuftNoise = fbm4(xy * 1.15 + vec2(23.6, 5.9));
  float fineGrain = vnoise(xy * 3.1) * 0.60 + vnoise(xy * 7.8) * 0.40;
  float microCracks = ridgedNoise(xy * 0.85 + vec2(12.3, 6.7));

  vec3 albedo = vec3(0.12);
  float roughness = 0.90;
  float metallic = 0.0;
  float bumpH = 0.0;
  vec3 emission = vec3(0.0);

  if (isProp) {
    int propKind = int(vMeta.z + 0.5);
    float propTint = vMeta.w;
    if (propKind == 3) {
      // Tree trunk: dark weathered bark
      vec3 barkA = vec3(0.068, 0.044, 0.028);
      vec3 barkB = vec3(0.045, 0.032, 0.022);
      albedo = mix(barkA, barkB, fineGrain);
      roughness = 0.94;
      bumpH = fineGrain * 0.06 * detailFade;
    } else if (propKind == 4) {
      // 3D Tree canopies (lush emerald woodland on Emerald, snow-dusted Nordic evergreens on Alpine)
      float t = clamp(propTint * 0.5 + 0.5, 0.0, 1.0);
      if (uTheme == 3) {
        vec3 deepPine = vec3(0.018, 0.058, 0.044);
        vec3 bluePine = vec3(0.032, 0.088, 0.068);
        vec3 pine = mix(deepPine, bluePine, t);
        float snowCap = smoothstep(0.42, 0.78, geomN.z + (fineGrain - 0.5) * 0.25);
        albedo = mix(pine, vec3(0.42, 0.48, 0.54), snowCap * 0.82);
        roughness = mix(0.86, 0.72, snowCap);
      } else {
        vec3 forestDeep = vec3(0.022, 0.068, 0.018);
        vec3 emeraldSun = vec3(0.072, 0.165, 0.032);
        vec3 warmOlive = vec3(0.095, 0.145, 0.030);
        albedo = mix(forestDeep, emeraldSun, smoothstep(0.05, 0.88, geomN.z * 0.65 + fineGrain * 0.35));
        albedo = mix(albedo, warmOlive, t * 0.42);
        albedo *= 0.85 + 0.30 * fineGrain;
        roughness = 0.85;
      }
      bumpH = fineGrain * 0.07 * detailFade;
    } else if (propKind == 5) {
      // Decorative scenic landmarks (OutpostDome, Monolith, WatchBeacon)
      if (propTint > 2.5) {
        // WatchBeacon glowing cyan sensor prism
        albedo = vec3(0.18, 0.82, 0.98);
        emission = vec3(0.22, 0.92, 1.0) * 2.1;
        roughness = 0.20;
      } else if (propTint > 1.5) {
        // Volcanic Monolith glowing ember rune band
        albedo = vec3(0.95, 0.42, 0.08);
        emission = vec3(1.0, 0.38, 0.06) * 2.4;
        roughness = 0.25;
      } else if (propTint > 0.5) {
        // OutpostDome glowing blue geodesic sanctuary dome
        albedo = vec3(0.06, 0.32, 0.78);
        emission = vec3(0.05, 0.28, 0.72) * (0.65 + 0.35 * geomN.z);
        metallic = 0.15;
        roughness = 0.22;
      } else {
        // Landmark stone/steel plinth & spire armor
        albedo = (uTheme == 2) ? vec3(0.055, 0.052, 0.058) : vec3(0.16, 0.18, 0.21);
        albedo *= 0.90 + 0.20 * fineGrain;
        metallic = 0.35;
        roughness = 0.52;
      }
    } else {
      // Boulders (1) and jagged Rock Spires (2)
      float t = clamp(propTint * 0.5 + 0.5, 0.0, 1.0);
      float topCap = smoothstep(0.55, 0.88, geomN.z);
      if (uTheme == 2) {
        // Volcanic jet-black obsidian & rust veins
        albedo = mix(vec3(0.025, 0.024, 0.028), vec3(0.078, 0.052, 0.042), t * 0.7 + medNoise * 0.3);
        albedo = mix(albedo, vec3(0.14, 0.068, 0.036), smoothstep(0.70, 0.92, microCracks) * 0.65);
        roughness = mix(0.68, 0.88, topCap);
      } else if (uTheme == 3) {
        // Dark alpine slate granite with snow frosting on upward facets
        albedo = mix(vec3(0.058, 0.066, 0.078), vec3(0.118, 0.128, 0.142), t);
        albedo = mix(albedo, vec3(0.44, 0.49, 0.55), topCap * 0.72);
        roughness = mix(0.88, 0.70, topCap);
      } else if (uTheme == 1) {
        // Coastal mossy limestone/granite boulders
        albedo = mix(vec3(0.068, 0.072, 0.068), vec3(0.148, 0.142, 0.125), t);
        albedo = mix(albedo, vec3(0.055, 0.115, 0.038), topCap * 0.55);
        roughness = 0.90;
      } else {
        vec3 basaltBoulder = vec3(0.052, 0.050, 0.052);
        vec3 sandstoneBoulder = vec3(0.145, 0.112, 0.082);
        albedo = mix(basaltBoulder, sandstoneBoulder, t);
        albedo = mix(albedo, vec3(0.135, 0.118, 0.092), topCap * 0.35);
        roughness = 0.91;
      }
      albedo *= 0.85 + 0.28 * fineGrain;
      bumpH = (fineGrain * 0.5 - microCracks * 0.45) * 0.06 * detailFade;
    }
  } else {
    // --- Compute theme-specific Low Ground, High Ground, Ramp, and Cliff materials ---
    vec3 lowAlbedo;
    float lowRoughness = 0.90;
    float lowBump = 0.0;

    vec3 highAlbedo;
    float highRoughness = 0.86;
    float highMetallic = 0.0;
    float highBump = 0.0;

    vec3 cliffAlbedo;
    float cliffRoughness = 0.90;
    float cliffBump = 0.0;

    float strataWarp = fbm4(xy * 0.36 + vec2(11.4, 5.2)) * 1.25;
    float strataCoord = z * 3.8 + strataWarp;
    float strataBandA = sin(strataCoord * 3.14159) * 0.5 + 0.5;
    float strataBandB = vnoise(vec2(strataCoord * 2.1, macroB * 4.5));
    float absNx = abs(geomN.x);
    float absNy = abs(geomN.y);
    float sideBlend = smoothstep(0.32, 0.68, absNx / max(absNx + absNy, 1e-4));
    float topMask = smoothstep(0.66, 0.92, geomN.z);
    float fracX = ridgedNoise(vec2(xy.y, z * 1.35) * 1.55 + vec2(strataWarp * 0.35));
    float fracY = ridgedNoise(vec2(xy.x, z * 1.35) * 1.55 + vec2(strataWarp * 0.35));
    float fracTop = ridgedNoise(xy * 1.25 + vec2(3.1, 8.7));
    float fracture = mix(mix(fracY, fracX, sideBlend), fracTop, topMask);

    if (uTheme == 1) {
      // === THEME 1: EMERALD ARCHIPELAGO (Vibrant SC2 island: lush emerald meadows, pale sand lanes, hex citadels) ===
      vec3 deepEmerald = vec3(0.044, 0.125, 0.024);
      vec3 midEmerald = vec3(0.088, 0.188, 0.036);
      vec3 sunlitMeadow = vec3(0.128, 0.212, 0.048);
      vec3 emeraldGrass = mix(deepEmerald, midEmerald, tuftNoise);
      emeraldGrass = mix(emeraldGrass, sunlitMeadow, smoothstep(0.42, 0.78, medNoise) * 0.55);
      vec3 paleSandLane = mix(vec3(0.195, 0.212, 0.172), vec3(0.258, 0.256, 0.212), medNoise);
      vec3 beachSand = mix(vec3(0.255, 0.242, 0.182), vec3(0.325, 0.295, 0.218), fineGrain);
      vec3 seabedSand = mix(vec3(0.115, 0.185, 0.175), vec3(0.215, 0.228, 0.180), smoothstep(-0.9, -0.2, z));

      // ~65% lush emerald grass meadows framing sweeping pale-sand tactical lanes and warm beaches
      float meadowField = macroA * 0.72 + macroB * 0.42 + (medNoise - 0.5) * 0.26;
      float grassZone = smoothstep(0.39, 0.56, meadowField) * (1.0 - smoothstep(0.20, 0.85, shore));
      lowAlbedo = mix(paleSandLane, emeraldGrass, grassZone);
      lowAlbedo = mix(lowAlbedo, beachSand, smoothstep(0.12, 0.85, shore) * 0.85);
      lowAlbedo = mix(lowAlbedo, seabedSand, smoothstep(-0.02, -0.35, z));
      vec3 coastalScree = mix(vec3(0.072, 0.080, 0.070), vec3(0.138, 0.136, 0.116), fineGrain);
      lowAlbedo = mix(lowAlbedo, coastalScree, talus * 0.52 * smoothstep(-0.1, 0.05, z));
      lowAlbedo *= 0.88 + 0.24 * fineGrain;
      lowRoughness = mix(0.88, 0.94, grassZone);
      lowBump = (tuftNoise * 0.55 + fineGrain * 0.35 + talus * 0.52) * 0.072;

      // Natural watchplateau emerald turf vs. Dark Armored Hex Citadel on main bases!
      vec3 watchGrass = mix(vec3(0.068, 0.168, 0.034), vec3(0.145, 0.195, 0.088), smoothstep(0.42, 0.76, macroB));
      watchGrass *= 0.88 + 0.24 * fineGrain;

      vec2 hex = hexPattern(xy * 0.48);
      float seamW = max(0.028, pixelFootprint * 0.65);
      float hexSeam = 1.0 - smoothstep(0.0, seamW, hex.x);
      float hexBevel = smoothstep(seamW, seamW * 3.2, hex.x);
      vec3 armorPlate = vec3(0.076, 0.088, 0.102) + vec3((hex.y - 0.5) * 0.020);
      armorPlate *= 0.93 + 0.09 * hexBevel;
      armorPlate = mix(armorPlate, vec3(0.030, 0.036, 0.044), hexSeam * 0.88);
      vec3 rimArmor = vec3(0.142, 0.155, 0.166) * (0.90 + 0.18 * fineGrain);
      armorPlate = mix(armorPlate, rimArmor, smoothstep(0.28, 0.78, talus) * 0.72);
      armorPlate *= 0.92 + 0.16 * fineGrain;

      highAlbedo = mix(watchGrass, armorPlate, citadel);
      highRoughness = mix(0.90, 0.54, citadel);
      highMetallic = mix(0.0, 0.30, citadel);
      highBump = mix(tuftNoise * 0.06, (-hexSeam * 0.55 + fineGrain * 0.18) * 0.052, citadel);

      // Coastal dark mountain rock cliffs with emerald moss caps
      vec3 darkSlate = vec3(0.052, 0.058, 0.058);
      vec3 warmStone = vec3(0.145, 0.132, 0.105);
      cliffAlbedo = mix(darkSlate, warmStone, smoothstep(0.20, 0.80, strataBandA));
      cliffAlbedo = mix(cliffAlbedo, vec3(0.092, 0.095, 0.088), strataBandB * 0.50);
      cliffAlbedo *= mix(1.0, 0.36, fracture);
      vec3 mossCap = mix(vec3(0.058, 0.142, 0.030), vec3(0.115, 0.152, 0.058), medNoise);
      cliffAlbedo = mix(cliffAlbedo, mossCap, topMask * 0.74);
      cliffAlbedo += vec3(0.025, 0.026, 0.022) * smoothstep(0.85, 1.50, z) * (1.0 - topMask * 0.65);
      cliffAlbedo *= 0.86 + 0.28 * fineGrain;
      cliffRoughness = 0.90;
      cliffBump = (strataBandA * 0.50 - fracture * 1.05 + fineGrain * 0.35) * 0.13;

    } else if (uTheme == 2) {
      // === THEME 2: VOLCANIC CALDERA (Dark basalt ash, rust-iron plains, glowing ember fissures, iron citadels) ===
      vec3 darkAsh = mix(vec3(0.046, 0.043, 0.046), vec3(0.086, 0.078, 0.075), medNoise);
      vec3 rustEarth = mix(vec3(0.138, 0.078, 0.044), vec3(0.185, 0.105, 0.054), tuftNoise);
      vec3 scorchedCrust = vec3(0.028, 0.025, 0.028);

      float rustLane = smoothstep(0.42, 0.68, macroA + (medNoise - 0.5) * 0.28) * (1.0 - shore * 0.75);
      lowAlbedo = mix(darkAsh, rustEarth, rustLane);
      lowAlbedo = mix(lowAlbedo, scorchedCrust, shore * 0.82);
      lowAlbedo *= mix(1.0, 0.52, microCracks * 0.72);
      // Glowing ember veins along molten lava shorelines
      float bankGlow = smoothstep(0.35, 0.92, shore) * smoothstep(0.32, 0.82, microCracks);
      emission += vec3(1.05, 0.28, 0.03) * bankGlow * 0.95;
      lowAlbedo *= 0.86 + 0.28 * fineGrain;
      lowRoughness = mix(0.86, 0.72, shore);
      lowBump = (tuftNoise * 0.36 - microCracks * 0.55 + fineGrain * 0.32) * 0.082;

      // Volcanic scorched charcoal/bronze mesas vs. Forged Dark Iron Main Citadels
      vec3 mesaCharcoal = mix(vec3(0.085, 0.072, 0.068), vec3(0.145, 0.098, 0.068), smoothstep(0.32, 0.72, macroB));
      mesaCharcoal *= mix(1.0, 0.55, microCracks * 0.65) * (0.88 + 0.24 * fineGrain);

      vec2 hex = hexPattern(xy * 0.48);
      float seamW = max(0.028, pixelFootprint * 0.65);
      float hexSeam = 1.0 - smoothstep(0.0, seamW, hex.x);
      float hexBevel = smoothstep(seamW, seamW * 3.2, hex.x);
      vec3 ironPlate = vec3(0.068, 0.066, 0.072) + vec3((hex.y - 0.5) * 0.018);
      ironPlate *= 0.92 + 0.10 * hexBevel;
      ironPlate = mix(ironPlate, vec3(0.026, 0.024, 0.028), hexSeam * 0.88);
      ironPlate = mix(ironPlate, vec3(0.165, 0.098, 0.056), smoothstep(0.32, 0.80, talus) * 0.55);
      ironPlate *= 0.90 + 0.20 * fineGrain;

      highAlbedo = mix(mesaCharcoal, ironPlate, citadel);
      highRoughness = mix(0.84, 0.48, citadel);
      highMetallic = mix(0.06, 0.44, citadel);
      highBump = mix(-microCracks * 0.065, (-hexSeam * 0.55 + fineGrain * 0.18) * 0.052, citadel);

      // Jet-black obsidian basalt cliffs with burnt-rust mineral bands
      vec3 obsidian = vec3(0.024, 0.023, 0.028);
      vec3 rustVein = vec3(0.155, 0.072, 0.035);
      cliffAlbedo = mix(obsidian, rustVein, smoothstep(0.32, 0.85, strataBandA) * 0.72);
      cliffAlbedo = mix(cliffAlbedo, vec3(0.068, 0.058, 0.055), strataBandB * 0.45);
      cliffAlbedo *= mix(1.0, 0.30, fracture);
      cliffAlbedo *= 0.86 + 0.28 * fineGrain;
      cliffRoughness = 0.78;
      cliffBump = (strataBandA * 0.55 - fracture * 1.15 + fineGrain * 0.35) * 0.14;

    } else if (uTheme == 3) {
      // === THEME 3: ALPINE FJORD (Windswept snowfields, glacial ice lanes, dark slate outcrops, steel bases) ===
      vec2 windUv = vec2(xy.x * 0.32 + xy.y * 0.18, -xy.x * 0.09 + xy.y * 0.16);
      float snowDrift = fbm4(windUv * 1.45);
      vec3 freshSnow = mix(vec3(0.34, 0.40, 0.48), vec3(0.48, 0.54, 0.61), snowDrift);
      vec3 glacierIce = mix(vec3(0.14, 0.26, 0.36), vec3(0.24, 0.36, 0.46), tuftNoise);
      vec3 frozenGravel = mix(vec3(0.088, 0.102, 0.118), vec3(0.142, 0.154, 0.168), fineGrain);
      vec3 fjordBed = vec3(0.055, 0.118, 0.162);

      float iceLane = smoothstep(0.42, 0.68, macroA + (medNoise - 0.5) * 0.28) * (1.0 - talus * 0.55);
      float gravelPatch = smoothstep(0.54, 0.76, macroB) * 0.52;
      lowAlbedo = mix(freshSnow, glacierIce, iceLane * 0.82);
      lowAlbedo = mix(lowAlbedo, frozenGravel, gravelPatch + talus * 0.62);
      lowAlbedo = mix(lowAlbedo, vec3(0.22, 0.34, 0.44), smoothstep(0.15, 0.85, shore) * 0.58);
      lowAlbedo = mix(lowAlbedo, fjordBed, smoothstep(-0.02, -0.35, z));
      lowAlbedo *= 0.92 + 0.16 * fineGrain;
      lowRoughness = mix(0.74, 0.32, iceLane * 0.82);
      lowBump = (snowDrift * 0.48 + fineGrain * 0.24 + talus * 0.55) * 0.060;

      // Snow-capped alpine ridges vs. Brushed Steel Alpine Citadels
      vec3 ridgeSnow = mix(vec3(0.40, 0.46, 0.54), vec3(0.19, 0.25, 0.31), smoothstep(0.46, 0.78, macroB));
      ridgeSnow *= 0.92 + 0.16 * fineGrain;

      vec2 hex = hexPattern(xy * 0.48);
      float seamW = max(0.028, pixelFootprint * 0.65);
      float hexSeam = 1.0 - smoothstep(0.0, seamW, hex.x);
      float hexBevel = smoothstep(seamW, seamW * 3.2, hex.x);
      vec3 steelPlate = vec3(0.118, 0.138, 0.162) + vec3((hex.y - 0.5) * 0.022);
      steelPlate *= 0.93 + 0.09 * hexBevel;
      steelPlate = mix(steelPlate, vec3(0.048, 0.058, 0.072), hexSeam * 0.85);
      steelPlate = mix(steelPlate, vec3(0.26, 0.32, 0.38), smoothstep(0.32, 0.80, talus) * 0.52);
      steelPlate *= 0.92 + 0.16 * fineGrain;

      highAlbedo = mix(ridgeSnow, steelPlate, citadel);
      highRoughness = mix(0.72, 0.46, citadel);
      highMetallic = mix(0.0, 0.40, citadel);
      highBump = mix(snowDrift * 0.048, (-hexSeam * 0.55 + fineGrain * 0.16) * 0.050, citadel);

      // Dramatic dark blue-grey alpine granite cliffs with bright white snow ledges
      vec3 darkGranite = vec3(0.046, 0.054, 0.068);
      vec3 coldSlate = vec3(0.118, 0.128, 0.144);
      cliffAlbedo = mix(darkGranite, coldSlate, smoothstep(0.20, 0.82, strataBandA));
      cliffAlbedo *= mix(1.0, 0.34, fracture);
      cliffAlbedo = mix(cliffAlbedo, vec3(0.44, 0.50, 0.57), topMask * 0.82);
      cliffAlbedo *= 0.88 + 0.24 * fineGrain;
      cliffRoughness = mix(0.88, 0.70, topMask);
      cliffBump = (strataBandA * 0.52 - fracture * 1.10 + fineGrain * 0.32) * 0.13;

    } else {
      // === THEME 0: FRONTIER CANYON (Default classic desert-meadow/sandstone look for Skirmish160x160 & 80x56) ===
      vec3 siennaDirt = mix(vec3(0.108, 0.078, 0.048), vec3(0.158, 0.114, 0.070), medNoise);
      vec3 meadowGrass = mix(vec3(0.044, 0.082, 0.032), vec3(0.082, 0.122, 0.048), tuftNoise);
      vec3 slateBedrock = mix(vec3(0.064, 0.066, 0.070), vec3(0.102, 0.098, 0.094), fineGrain);
      float grassField = smoothstep(0.38, 0.64, macroA + (medNoise - 0.5) * 0.32) * (1.0 - talus * 0.82);
      float bedrockField = smoothstep(0.54, 0.74, macroB + (tuftNoise - 0.5) * 0.22) * 0.75;
      lowAlbedo = mix(siennaDirt, meadowGrass, grassField);
      lowAlbedo = mix(lowAlbedo, slateBedrock, bedrockField);
      lowAlbedo *= mix(1.0, 0.78, microCracks * (1.0 - grassField) * 0.55);
      vec3 talusRock = mix(vec3(0.054, 0.050, 0.046), vec3(0.118, 0.100, 0.080), smoothstep(0.32, 0.74, fineGrain));
      lowAlbedo = mix(lowAlbedo, talusRock, talus * (0.52 + 0.38 * medNoise));
      lowAlbedo *= 0.86 + 0.28 * fineGrain;
      lowRoughness = mix(0.94, 0.84, bedrockField);
      lowBump = (tuftNoise * 0.48 + fineGrain * 0.38 - microCracks * 0.28 + talus * 0.60) * 0.075;

      vec3 plateauSandstone = mix(vec3(0.132, 0.112, 0.084), vec3(0.188, 0.156, 0.114), medNoise);
      vec3 weatheredLimestone = mix(vec3(0.152, 0.146, 0.132), vec3(0.114, 0.115, 0.112), tuftNoise);
      float limestonePatch = smoothstep(0.38, 0.66, macroB + (medNoise - 0.5) * 0.28);
      highAlbedo = mix(plateauSandstone, weatheredLimestone, limestonePatch * 0.68);
      highAlbedo *= mix(1.0, 0.72, microCracks * 0.45);
      highAlbedo = mix(highAlbedo, vec3(0.195, 0.158, 0.110), talus * 0.42);
      highAlbedo *= 0.86 + 0.28 * fineGrain;
      highRoughness = 0.89;
      highBump = (-microCracks * 0.42 + tuftNoise * 0.36 + fineGrain * 0.34) * 0.068;

      vec3 darkBasalt = vec3(0.042, 0.040, 0.043);
      vec3 rustSandstone = vec3(0.148, 0.100, 0.064);
      cliffAlbedo = mix(darkBasalt, rustSandstone, smoothstep(0.18, 0.80, strataBandA));
      cliffAlbedo = mix(cliffAlbedo, vec3(0.088, 0.078, 0.068), strataBandB * 0.58);
      cliffAlbedo *= mix(1.0, 0.34, fracture);
      vec3 ledgeEarth = mix(vec3(0.132, 0.110, 0.082), vec3(0.058, 0.088, 0.038), smoothstep(0.42, 0.68, macroA));
      cliffAlbedo = mix(cliffAlbedo, ledgeEarth, topMask * (0.42 + 0.34 * medNoise));
      cliffAlbedo *= 0.86 + 0.28 * fineGrain;
      cliffRoughness = mix(0.93, 0.84, topMask);
      cliffBump = (strataBandA * 0.52 - fracture * 1.05 + fineGrain * 0.36) * 0.13;
    }

    // --- Ramps (contour-aligned ribbed decking via exact elevation z — immune to curved/diagonal ramp moire) ---
    vec3 rampAlbedo;
    float rampRoughness = 0.74;
    float rampMetallic = 0.0;
    float rampBump = 0.0;
    vec3 rampBaseTint = (uTheme == 2) ? vec3(0.088, 0.082, 0.080)
      : (uTheme == 3) ? vec3(0.128, 0.148, 0.172)
      : (uTheme == 1) ? vec3(0.118, 0.126, 0.124)
      : vec3(0.145, 0.142, 0.128);
    float rampSlope = length(geomN.xy);
    if (rampSlope > 0.10) {
      float ribMask = smoothstep(0.22, 0.58, vWeights.z) * smoothstep(0.10, 0.28, rampSlope);
      float ribPhase = fract(z * 4.8);
      float ribProfile = smoothstep(0.12, 0.30, ribPhase) * (1.0 - smoothstep(0.70, 0.88, ribPhase));
      float groove = (1.0 - ribProfile) * ribMask;
      vec3 ribbed = mix(rampBaseTint * 0.48, mix(rampBaseTint, rampBaseTint * 1.30, ribProfile), 0.35 + 0.65 * ribProfile);
      rampAlbedo = mix(rampBaseTint, ribbed, ribMask);
      rampAlbedo *= 0.90 + 0.20 * fineGrain;
      rampRoughness = mix(0.58, 0.86, groove * 0.65);
      rampMetallic = (uTheme == 0) ? 0.0 : 0.24 * ribMask;
      rampBump = (ribProfile * 0.85 * ribMask + fineGrain * 0.18) * 0.075;
    } else {
      float crack = ridgedNoise(xy * 1.35 + vec2(5.2, 11.8));
      rampAlbedo = rampBaseTint * (0.86 + 0.26 * fineGrain) * mix(1.0, 0.54, crack);
      rampRoughness = 0.88;
      rampBump = (-crack * 0.58 + fineGrain * 0.28) * 0.065;
    }

    // --- Crisp material blending ---
    vec4 w = max(vWeights, vec4(0.0));
    // Keep sunken water beds out of cliff-rock steepness detection so sandy beaches slope smoothly into water
    float aboveWater = smoothstep(-0.08, 0.05, z);
    float slopeRock = smoothstep(0.86, 0.62, geomN.z) * (1.0 - clamp(w.z * 1.35, 0.0, 1.0)) * aboveWater;
    float cliffW = max(smoothstep(0.22, 0.58, w.w), slopeRock);
    float rem = max(1.0 - cliffW, 0.0);
    float nonCliffSum = max(w.x + w.y + w.z, 1e-4);
    float wLow = (w.x / nonCliffSum) * rem;
    float wHigh = (w.y / nonCliffSum) * rem;
    float wRamp = (w.z / nonCliffSum) * rem;

    albedo = lowAlbedo * wLow + highAlbedo * wHigh + rampAlbedo * wRamp + cliffAlbedo * cliffW;
    roughness = lowRoughness * wLow + highRoughness * wHigh + rampRoughness * wRamp + cliffRoughness * cliffW;
    metallic = highMetallic * wHigh + rampMetallic * wRamp;
    bumpH = (lowBump * wLow + highBump * wHigh + rampBump * wRamp + cliffBump * cliffW) * detailFade;

    float buildableMask = wLow + wHigh;
    if (uGridStrength > 0.001 && buildableMask > 0.05) {
      vec2 f = fract(xy);
      vec2 gridDist = min(f, 1.0 - f);
      vec2 fw = max(fwidth(xy), vec2(0.001));
      vec2 gridLine = 1.0 - smoothstep(vec2(0.0), fw * 1.25, gridDist);
      float gridAlpha = max(gridLine.x, gridLine.y) * uGridStrength * buildableMask;
      albedo = mix(albedo, vec3(0.40, 0.56, 0.58), gridAlpha);
    }
  }

  // --- Linear PBR Sun + Hemisphere Ambient + 5x5 PCF Shadow Map ---
  vec3 N = perturbNormal(geomN, vWorldPos, bumpH);
  vec3 V = normalize(uEye - vWorldPos);
  vec3 L = uTowardSun;
  vec3 H = normalize(L + V);
  float NdotL = max(dot(N, L), 0.0);
  float NdotV = max(dot(N, V), 1e-3);
  float NdotH = max(dot(N, H), 0.0);

  vec3 F0 = mix(vec3(0.035), albedo, metallic);
  vec3 diffuse = albedo * (1.0 - metallic);
  float a2 = pow(max(roughness, 0.16), 4.0);
  float denom = NdotH * NdotH * (a2 - 1.0) + 1.0;
  float k = (roughness + 1.0) * (roughness + 1.0) / 8.0;
  float visibility = 0.25 / ((NdotL * (1.0 - k) + k) * (NdotV * (1.0 - k) + k));
  vec3 fresnel = F0 + (1.0 - F0) * pow(1.0 - max(dot(V, H), 0.0), 5.0);
  vec3 specular = fresnel * (a2 / (denom * denom)) * visibility;

  float shadowBias = mix(0.035, 0.115, 1.0 - NdotL);
  float sun = (NdotL > 0.0)
    ? sunVisibility(uShadowMap, uLightViewProj * vec4(vWorldPos + geomN * shadowBias, 1.0))
    : 0.0;
  vec3 ambient = mix(GroundColor, SkyColor, N.z * 0.5 + 0.5) * bakedAo;
  vec3 bounce = vec3(0.055, 0.048, 0.040) * max(dot(N, vec3(-L.x, -L.y, 0.25)), 0.0) * bakedAo;

  vec3 linearColor = (diffuse + specular) * SunColor * NdotL * sun + diffuse * (ambient + bounce) + emission;

  vec2 edgeDist = min(xy, uMapSize - xy);
  float borderFade = smoothstep(0.0, 1.2, min(edgeDist.x, edgeDist.y));
  linearColor *= mix(0.64, 1.0, borderFade);

  vec3 shown = pow(tonemap(linearColor), vec3(1.0 / 2.2));
  if (uFogEnabled == 1) {
    shown = applyFog(shown, uFogTex, xy, uMapSize);
  }
  FragColor = vec4(shown, 1.0);
}
