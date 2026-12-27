#version 460 core
in vec3 vWorldPos;
in vec3 vNormal;
in vec4 vWeights; // low ground, high ground and its cliffs, ramp, natural ridge
in vec4 vEdges;   // distances to cliff foot, water, ramp border and main base (see TerrainMesh)
in vec4 vCover;   // ambient occlusion, main base mask, vegetation, paving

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
#include "sunlight.glsl"
#include "noise.glsl"

const float CliffHeight = 1.5;

// Linear colors of one kind of map
struct Palette {
  vec3 turfDark, turfMid, turfLight; // plants, ash or snow
  vec3 soilDark, soilLight;
  vec3 stoneDark, stoneLight;        // flagstones
  vec3 rockDark, rockLight;          // cliffs
  vec3 shore;                        // sand, scorched crust or ice next to the water
  vec3 bed;                          // under water
  vec3 panelDark, panelLight;        // armored main bases
  vec3 trim;                         // border stones and frames
  vec3 accent;                       // lights set into the bases
};

const Palette Palettes[4] = Palette[4](
  Palette(
    vec3(0.036, 0.046, 0.016), vec3(0.076, 0.082, 0.028), vec3(0.138, 0.122, 0.050),
    vec3(0.092, 0.054, 0.030), vec3(0.182, 0.116, 0.066),
    vec3(0.105, 0.084, 0.060), vec3(0.212, 0.170, 0.120),
    vec3(0.120, 0.074, 0.046), vec3(0.310, 0.195, 0.115),
    vec3(0.340, 0.250, 0.150), vec3(0.120, 0.130, 0.100),
    vec3(0.130, 0.125, 0.120), vec3(0.230, 0.215, 0.195),
    vec3(0.260, 0.205, 0.140), vec3(1.00, 0.62, 0.22)
  ),
  Palette(
    vec3(0.018, 0.043, 0.012), vec3(0.042, 0.086, 0.019), vec3(0.096, 0.138, 0.034),
    vec3(0.072, 0.050, 0.030), vec3(0.150, 0.110, 0.066),
    vec3(0.088, 0.088, 0.075), vec3(0.200, 0.188, 0.152),
    vec3(0.088, 0.082, 0.070), vec3(0.245, 0.220, 0.172),
    vec3(0.460, 0.385, 0.245), vec3(0.180, 0.215, 0.165),
    vec3(0.060, 0.074, 0.088), vec3(0.128, 0.148, 0.165),
    vec3(0.285, 0.275, 0.235), vec3(0.12, 0.72, 1.00)
  ),
  Palette(
    vec3(0.034, 0.030, 0.032), vec3(0.066, 0.056, 0.055), vec3(0.112, 0.090, 0.082),
    vec3(0.062, 0.034, 0.024), vec3(0.122, 0.068, 0.043),
    vec3(0.070, 0.063, 0.064), vec3(0.148, 0.126, 0.120),
    vec3(0.036, 0.031, 0.034), vec3(0.128, 0.096, 0.084),
    vec3(0.030, 0.024, 0.025), vec3(0.030, 0.018, 0.016),
    vec3(0.062, 0.056, 0.061), vec3(0.142, 0.122, 0.118),
    vec3(0.200, 0.138, 0.092), vec3(1.00, 0.30, 0.05)
  ),
  Palette(
    vec3(0.350, 0.430, 0.550), vec3(0.540, 0.615, 0.710), vec3(0.720, 0.775, 0.840),
    vec3(0.088, 0.100, 0.118), vec3(0.185, 0.202, 0.225),
    vec3(0.140, 0.158, 0.185), vec3(0.275, 0.300, 0.338),
    vec3(0.068, 0.076, 0.094), vec3(0.200, 0.215, 0.242),
    vec3(0.300, 0.420, 0.510), vec3(0.060, 0.125, 0.165),
    vec3(0.078, 0.092, 0.112), vec3(0.160, 0.180, 0.208),
    vec3(0.330, 0.360, 0.400), vec3(0.25, 0.80, 1.00)
  )
);

// One layer of ground: `slope` is how its surface leans within its own plane, `height` decides which layer shows
struct Surf {
  vec3 albedo;
  float rough;
  float metal;
  vec2 slope;
  float height;
  vec3 glow;
};

float pixelTiles; // size of a pixel on the ground
float detail;     // 1 close up, 0 where fine structure would only flicker

// Crisp transition: where `amount` is halfway, the higher of the two layers covers the other
Surf blend(Surf a, Surf b, float amount) {
  float t = smoothstep(0.42, 0.58, amount + (b.height - a.height) * 0.45 * amount * (1.0 - amount) * 4.0);
  return Surf(mix(a.albedo, b.albedo, t), mix(a.rough, b.rough, t), mix(a.metal, b.metal, t),
    mix(a.slope, b.slope, t), mix(a.height, b.height, t), mix(a.glow, b.glow, t));
}

// Share of a line of half width `w` at distance `d` from its middle, never thinner than a pixel
float lineMask(float d, float w) {
  float soft = max(pixelTiles, w * 0.35);
  return (1.0 - smoothstep(w, w + soft, abs(d))) * min(1.0, w * 2.0 / soft + 0.35);
}

// Grass, ash or snow
Surf turf(vec2 p, Palette pal) {
  vec3 broad = fbmd(p * 0.55 + 7.3);
  vec3 tufts = fbmd(p * 2.6 + 3.1);
  vec3 blades = noised(p * (uTheme == 2 ? vec2(14.0) : vec2(11.0, 6.5)) + tufts.x * 3.0);
  float tone = broad.x * 0.55 + tufts.x * 0.45;
  vec3 col = mix(pal.turfDark, pal.turfMid, smoothstep(0.28, 0.52, tone));
  col = mix(col, pal.turfLight, smoothstep(0.50, 0.74, tone));
  bool snow = uTheme == 3;
  col *= snow ? 0.96 + 0.08 * blades.x : 1.0 + (blades.x - 0.5) * 0.62 * detail;
  vec2 slope = snow ? broad.yz * 0.34 + tufts.yz * 0.20 : tufts.yz * 0.34 + blades.yz * 0.9 * detail;
  if (uTheme == 2) {
    // Dried ash: cracked into thin sheets
    vec4 sheet = cells(p * 1.5 + (broad.yz) * 0.10);
    float open = smoothstep(0.30, 0.62, broad.x);
    col *= 1.0 - 0.55 * open * (1.0 - smoothstep(0.010, 0.050, sheet.x));
    col *= 0.88 + 0.24 * sheet.w * open;
    slope = tufts.yz * 0.30 + blades.yz * 0.14 * detail + sheet.yz * open * smoothstep(0.10, 0.02, sheet.x) * 0.9;
  }
  return Surf(col, snow ? 0.62 : 0.92, 0.0, slope * (snow ? 0.7 : 0.45), 0.35 + tufts.x * 0.5, vec3(0.0));
}

// Bare earth with embedded pebbles
Surf soil(vec2 p, Palette pal, float rubble) {
  vec3 broad = fbmd(p * 0.8 + 21.7);
  mat2 turned = OctaveTurn * 7.0;
  vec3 grain = fbmd(turned * p);
  grain.yz = grain.yz * turned / 7.0;
  vec3 col = mix(pal.soilDark, pal.soilLight, smoothstep(0.25, 0.75, broad.x)) * (0.86 + 0.28 * grain.x);
  vec2 slope = broad.yz * 0.28 + grain.yz * 0.22 * detail;
  float height = broad.x * 0.5;
  vec4 stoneCell = cells(p * 3.4);
  float present = step(1.0 - 0.16 - rubble * 0.55, stoneCell.w);
  float body = smoothstep(0.10, 0.22, stoneCell.x) * present;
  vec3 pebble = mix(pal.rockDark, pal.stoneLight, fract(stoneCell.w * 17.3)) * (0.85 + 0.3 * grain.x);
  float shadowRing = smoothstep(0.02, 0.10, stoneCell.x) * (1.0 - body) * present;
  col = mix(col * (1.0 - shadowRing * 0.45), pebble, body);
  slope += stoneCell.yz * smoothstep(0.34, 0.12, stoneCell.x) * body * 0.9;
  return Surf(col, 0.94, 0.0, slope, height + body * 0.5, vec3(0.0));
}

// Old irregular flagstones, their seams filled with `filler`
Surf flagstones(vec2 p, Palette pal, Surf filler, float wear) {
  vec2 warp = (vec2(vnoise(p * 1.7), vnoise(p * 1.7 + 31.0)) - 0.5) * 0.14;
  vec4 c = cells(p * 1.12 + warp);
  float edge = c.x / 1.12;
  float seam = 0.045 + 0.10 * wear * vnoise(p * 1.3 + 9.0);
  vec3 grain = fbmd(p * 4.5);
  seam += 0.30 * smoothstep(0.56, 0.74, fbm(p * 0.9 + 17.0) + (grain.x - 0.5) * 0.35) * wear;
  float stone = smoothstep(seam, seam + max(0.035, pixelTiles * 1.2), edge) * step(0.14 * wear, c.w);
  vec3 col = mix(pal.stoneDark, pal.stoneLight, clamp(c.w * 0.75 + (grain.x - 0.5) * 0.7 + 0.12, 0.0, 1.0));
  col *= 0.82 + 0.36 * vnoise(p * 0.45 + 70.0);
  col *= 0.80 + 0.20 * smoothstep(seam, seam + 0.12, edge);
  vec2 lean = (vec2(fract(c.w * 31.7), fract(c.w * 57.3)) - 0.5) * 0.16;
  vec2 bevel = c.yz * (1.0 - smoothstep(seam, seam + 0.10, edge)) * 0.95;
  Surf s = Surf(col, 0.80, 0.0, lean + bevel + grain.yz * 0.10 * detail, 0.8, vec3(0.0));
  Surf gap = filler;
  gap.albedo *= 0.62;
  return Surf(mix(gap.albedo, s.albedo, stone), mix(gap.rough, s.rough, stone), 0.0, mix(gap.slope, s.slope, stone),
    mix(0.3, 0.8, stone), gap.glow * (1.0 - stone));
}

// Machined floor of a main base: big framed plates, each divided its own way, with a few lights in the frames
Surf panels(vec2 p, Palette pal) {
  const float Size = 6.0;
  const float Frame = 0.24;
  vec2 q = p / Size;
  vec2 id = floor(q);
  vec2 f = (q - id) * Size;
  vec2 fromEdge = min(f, Size - f);
  float edge = min(fromEdge.x, fromEdge.y);
  vec2 edgeDir = (fromEdge.x < fromEdge.y) ? vec2(f.x < Size * 0.5 ? -1.0 : 1.0, 0.0)
    : vec2(0.0, f.y < Size * 0.5 ? -1.0 : 1.0);
  float r = hash21(id);
  float kind = r < 0.34 ? 0.0 : r < 0.56 ? 1.0 : r < 0.78 ? 2.0 : r < 0.90 ? 3.0 : 4.0;

  // Smaller plates inside the frame
  vec2 inner = f - Frame;
  float innerSize = Size - 2.0 * Frame;
  vec2 split = (kind < 1.0) ? vec2(2.0) : (kind < 2.0) ? vec2(1.0, 3.0) : (kind < 3.0) ? vec2(3.0, 1.0)
    : (kind < 4.0) ? vec2(4.0) : vec2(1.0);
  vec2 cellSize = innerSize / split;
  vec2 sub = floor(clamp(inner / cellSize, vec2(0.0), split - 1.0));
  vec2 g = inner - sub * cellSize;
  vec2 toSide = min(g, cellSize - g);
  float subEdge = min(toSide.x, toSide.y);
  vec2 subDir = (toSide.x < toSide.y) ? vec2(g.x < cellSize.x * 0.5 ? -1.0 : 1.0, 0.0)
    : vec2(0.0, g.y < cellSize.y * 0.5 ? -1.0 : 1.0);
  float shade = hash21(id * 7.0 + sub + 13.0);

  vec3 wear = fbmd(p * 1.1 + 5.0);
  float scratches = vnoise(p * vec2(3.0, 23.0)) * 0.5 + vnoise(p * vec2(27.0, 4.0)) * 0.5;
  bool frame = edge < Frame;
  vec3 col = frame ? mix(pal.panelLight, pal.trim, 0.12) : mix(pal.panelDark, pal.panelLight, 0.30 + shade * 0.40);
  float metal = frame ? 0.30 : 0.38;
  float rough = 0.50 + 0.20 * wear.x;
  vec2 slope = vec2(0.0);

  float plateSeam = lineMask(edge, 0.030);
  float frameSeam = lineMask(edge - Frame, 0.020);
  float subSeam = frame ? 0.0 : lineMask(subEdge, 0.020);
  slope += edgeDir * (1.0 - smoothstep(0.030, 0.085, edge)) * 0.9;
  if (!frame) {
    slope += subDir * (1.0 - smoothstep(0.02, 0.075, subEdge)) * 0.8;
    if (kind >= 4.0) {
      // A round hatch in the middle of undivided plates
      vec2 c = f - Size * 0.5;
      float d = length(c);
      float ring = lineMask(d - 1.0, 0.030) + lineMask(d - 0.62, 0.018);
      float spokes = d > 0.62 && d < 1.0 ? lineMask(sin(atan(c.y, c.x) * 4.0) * d * 0.25, 0.012) : 0.0;
      col = mix(col, pal.trim * 0.75, smoothstep(1.03, 1.0, d) * smoothstep(0.62, 0.65, d) * 0.35);
      col *= 1.0 - 0.65 * clamp(ring + spokes, 0.0, 1.0);
    } else if (kind >= 3.0 && shade > 0.72) {
      // Vents
      float slat = fract(g.y * 7.0);
      col *= mix(1.0, 0.45, smoothstep(0.45, 0.55, slat) * detail * step(0.09, subEdge));
    }
  }
  // Bolts in the corners of the frame
  vec2 bolt = fromEdge - Frame * 0.5;
  float boltMask = 1.0 - smoothstep(0.040, 0.040 + pixelTiles, length(bolt));
  col = mix(col, pal.trim * 0.9, boltMask * 0.7);

  col *= 1.0 - clamp(0.70 * plateSeam + 0.55 * frameSeam + 0.50 * subSeam, 0.0, 0.8);
  col *= 0.74 + 0.42 * wear.x + (scratches - 0.5) * 0.16 * detail;
  col *= 0.70 + 0.60 * fbm(p * 0.13 + 40.0);
  // Dirt from the surroundings settles on it
  float drift = fbm(p * 0.42 + 23.0) + (wear.x - 0.5) * 0.45;
  if (uTheme == 3) col = mix(col, pal.turfMid, smoothstep(0.66, 0.74, drift) * 0.85);
  else col = mix(col, pal.soilDark, smoothstep(0.52, 0.80, drift) * 0.55);

  // Light strips along the middle of some frames
  float strip = lineMask(edge - Frame * 0.5, 0.022) * step(0.80, fract(r * 13.0));
  vec2 alongFrame = (fromEdge.x < fromEdge.y) ? f.yy : f.xx;
  strip *= smoothstep(2.35, 2.40, alongFrame.x) * smoothstep(3.65, 3.60, alongFrame.x);
  return Surf(mix(col, pal.accent * 0.5, strip), rough, metal, slope + wear.yz * 0.05, 0.7, pal.accent * strip * 0.9);
}

// Border of cut blocks; `across` runs over its width (0..1) and `along` follows it in tiles
Surf border(float across, float along, vec2 outward, Palette pal, bool armored) {
  float lengthwise = armored ? 1.6 : 0.85;
  float joint = abs(fract(along / lengthwise) - 0.5) * lengthwise;
  float jointMask = lineMask(lengthwise * 0.5 - joint, 0.022);
  float side = min(across, 1.0 - across);
  float shade = hash21(vec2(floor(along / lengthwise), 3.0));
  float grain = fbm(vWorldPos.xy * 5.0);
  vec3 col = pal.trim * (0.72 + 0.22 * shade + 0.30 * grain);
  if (armored) col = mix(col, pal.panelLight * 1.25, 0.45);
  col *= 1.0 - 0.60 * max(jointMask, 1.0 - smoothstep(0.02, 0.10, side));
  vec2 slope = outward * ((across > 0.5 ? -1.0 : 1.0) * (1.0 - smoothstep(0.05, 0.22, side))) * 0.7;
  return Surf(col, armored ? 0.46 : 0.78, armored ? 0.35 : 0.0, slope, 1.0, vec3(0.0));
}

// Broken rock seen in one plane: big tilted facets, split again by smaller ones
Surf rockFace(vec2 p, Palette pal) {
  vec2 warp = (vec2(vnoise(p * 1.3 + 3.0), vnoise(p * 1.3 + 47.0)) - 0.5) * 0.5;
  vec4 big = cells(p * vec2(1.25, 0.80) + warp);
  vec4 small = cells(p * vec2(3.3, 2.3) + warp * 2.0 + big.w * 9.0);
  vec2 lean = (vec2(fract(big.w * 37.1), fract(big.w * 91.7)) - 0.5) * 1.15;
  lean += (vec2(fract(small.w * 37.1), fract(small.w * 91.7)) - 0.5) * 0.65;
  float cracks = smoothstep(0.015, 0.085, big.x) * mix(1.0, smoothstep(0.0, 0.07, small.x), 0.55);
  float grain = fbm(p * 5.5);
  float tone = big.w * 0.45 + small.w * 0.25 + grain * 0.45 - 0.08;
  vec3 col = mix(pal.rockDark, pal.rockLight, clamp(tone, 0.0, 1.0));
  col *= mix(0.30, 1.0, cracks) * (0.90 + 0.20 * grain);
  return Surf(col, 0.90, 0.0, lean, 0.6, vec3(0.0));
}

// Outer wall of an armored base; `p` is (along the wall, height)
Surf wallFace(vec2 p, Palette pal) {
  float level = p.y / CliffHeight;
  float along = p.x / 2.0;
  float id = floor(along);
  float x = abs(fract(along) - 0.5) * 2.0;
  float r = hash21(vec2(id, 11.0));
  vec3 col = mix(pal.panelDark, pal.panelLight, 0.25 + 0.5 * r);
  bool base = level < 0.20;
  bool cap = level > 0.80;
  if (base) col = pal.panelDark * 0.62;
  if (cap) col = mix(pal.panelLight, pal.trim, 0.55);
  float seams = max(lineMask(1.0 - x, 0.030), max(lineMask(p.y - 0.20 * CliffHeight, 0.030),
    lineMask(p.y - 0.80 * CliffHeight, 0.030)));
  float inset = (!base && !cap) ? smoothstep(0.72, 0.66, x) * smoothstep(0.30, 0.33, level) * smoothstep(0.70, 0.67, level)
    : 0.0;
  col *= mix(1.0, 0.58, inset);
  col *= (1.0 - 0.65 * seams) * (0.76 + 0.40 * fbm(p * vec2(1.6, 0.7) + 3.0));
  float light = (r > 0.55) ? lineMask(level - 0.50, 0.035) * step(x, 0.42) : 0.0;
  return Surf(mix(col, pal.accent * 0.5, light), 0.48, 0.40, vec2(0.0), 0.6, pal.accent * light * 1.7);
}

// Follows straight and diagonal edges, giving a coordinate along them that does not swing with small bends
vec2 snappedEdgeDirection(vec2 toward) {
  if (dot(toward, toward) < 1e-8) return vec2(1.0, 0.0); // atan(0, 0) is undefined
  float angle = atan(toward.y, toward.x);
  float snapped = round(angle / 0.78539816) * 0.78539816;
  return vec2(cos(snapped), sin(snapped));
}

void main() {
  Palette pal = Palettes[uTheme];
  vec3 geomN = normalize(vNormal);
  vec2 xy = vWorldPos.xy;
  float z = vWorldPos.z;
  float rise = vEdges.x;
  float shore = vEdges.y;
  float onRamp = vEdges.z;
  float ao = vCover.x;
  float baseMask = vCover.y;

  // Direction in which the cliff rises, from screen derivatives of the smoothed distance
  vec2 dx = dFdx(xy);
  vec2 dy = dFdy(xy);
  float area = dx.x * dy.y - dx.y * dy.x;
  vec2 riseDir = vec2(1.0, 0.0);
  vec2 rampDir = vec2(1.0, 0.0);
  if (abs(area) > 1e-9) {
    vec2 a = vec2(dFdx(rise), dFdy(rise));
    vec2 b = vec2(dFdx(onRamp), dFdy(onRamp));
    riseDir = vec2(dy.y * a.x - dx.y * a.y, dx.x * a.y - dy.x * a.x) / area;
    rampDir = vec2(dy.y * b.x - dx.y * b.y, dx.x * b.y - dy.x * b.x) / area;
  }
  pixelTiles = clamp(max(length(dx), length(dy)), 0.004, 0.5);
  detail = smoothstep(0.10, 0.028, pixelTiles);

  vec4 w = max(vWeights, vec4(0.0));
  w /= max(w.x + w.y + w.z + w.w, 1e-4);
  // Cliffs cut across tile corners; what is left level at their foot looks like the ground in front of them
  float leftOver = smoothstep(0.16, 0.06, z) * (1.0 - w.z);
  w.x += (w.y + w.w) * leftOver;
  w.yw *= 1.0 - leftOver;
  bool armored = baseMask > 0.5 && leftOver < 0.5;
  float overgrown = (uTheme == 1 || uTheme == 3) ? mix(vCover.z, 1.0, w.w * 0.85) : vCover.z;
  float ragged = (fbm(xy * 1.4 + 11.0) - 0.5) * 0.9;

  // --- What lies on flat ground
  float foot = (w.z > 0.05) ? 0.0 : smoothstep(-1.25, -0.10, rise + ragged * 0.5) * smoothstep(0.6, 0.1, z);
  Surf turfLayer = Surf(vec3(0.0), 1.0, 0.0, vec2(0.0), 0.0, vec3(0.0));
  Surf ground = turfLayer;
  if (!armored) {
    // Layers are costly, so each one is only computed where it can show
    float growth = clamp(overgrown + ragged * 0.55 - foot * 0.9, 0.0, 1.0);
    float paving = clamp(vCover.w + w.y * 0.80 + ragged * 0.6 - foot * 0.5 - smoothstep(1.6, 0.4, shore), 0.0, 1.0);
    paving *= 1.0 - w.w;
    // It also fills seams, covers level ramps and hangs over cliffs
    if (growth > 0.0 || paving > 0.02 || w.z > 0.02 || geomN.z < 0.86) turfLayer = turf(xy, pal);
    if (growth < 1.0) ground = blend(soil(xy, pal, foot), turfLayer, growth);
    else ground = turfLayer;
    if (paving > 0.02) ground = blend(ground, flagstones(xy, pal, turfLayer, 0.4 + 0.6 * overgrown), paving);
    if (uTheme == 3 && w.x > 0.3) {
      // Frozen puddles, much paler than open water because units can walk on them
      float ice = smoothstep(0.60, 0.68, fbm(xy * 0.21 + 91.0) + ragged * 0.05) * (1.0 - foot);
      if (ice > 0.0) {
        vec4 sheet = cells(xy * 0.55 + 3.0);
        vec3 iceColor = mix(vec3(0.185, 0.280, 0.350), vec3(0.350, 0.465, 0.540), smoothstep(0.25, 0.75, fbm(xy * 0.8)));
        float veins = lineMask(sheet.x, 0.010) * smoothstep(0.35, 0.65, vnoise(xy * 0.8 + 5.0));
        iceColor = mix(iceColor, vec3(0.62, 0.73, 0.80), veins * 0.6);
        ground = blend(ground, Surf(iceColor, 0.30, 0.0, vec2(0.0), 0.4, vec3(0.0)), ice);
      }
    }
  }

  // --- Shore and the bed under water
  if (shore < 2.6 && w.x > 0.02) {
    vec3 ripple = noised(xy * vec2(2.0, 5.5) + fbm(xy * 0.7) * 5.0);
    vec3 grain = noised(xy * 16.0);
    vec3 beach = pal.shore * (0.84 + 0.20 * ripple.x + 0.16 * grain.x * detail);
    beach *= mix(0.52, 1.0, smoothstep(-0.05, 0.75, shore + ragged * 0.3)); // wet close to the water
    float beachRough = mix(0.42, 0.93, smoothstep(0.0, 0.7, shore));
    Surf beachLayer = Surf(beach, beachRough, 0.0, ripple.yz * 0.05 * detail, 0.45, vec3(0.0));
    if (uTheme == 2) {
      // Crust that cracks open over the lava
      vec4 plate = cells(xy * 0.95 + (vec2(vnoise(xy * 1.9), vnoise(xy * 1.9 + 40.0)) - 0.5) * 0.45);
      float heat = smoothstep(1.3, -0.1, shore + ragged * 1.6);
      beachLayer.albedo = pal.shore * (0.7 + plate.w * 0.9);
      beachLayer.slope = plate.yz * smoothstep(0.16, 0.02, plate.x) * 0.8;
      beachLayer.glow = vec3(1.0, 0.24, 0.025) * smoothstep(0.070 * heat + 0.004, 0.0, plate.x) * heat * 1.1;
    }
    ground = blend(ground, beachLayer, smoothstep(2.3, 0.7, shore + ragged * 1.3));
    vec3 bed = pal.bed * (0.75 + 0.5 * fbm(xy * 1.6));
    ground.albedo = mix(ground.albedo, bed, smoothstep(-0.12, -0.75, z));
  }

  // --- Armored floors, with a ring around the command center
  if (armored) {
    Surf floorLayer = panels(xy, pal);
    float d = vEdges.w;
    float pad = lineMask(d - 5.2, 0.17);
    float padLight = lineMask(d - 5.2, 0.030) * step(0.35, fract((xy.x + xy.y) * 0.5));
    floorLayer.albedo = mix(floorLayer.albedo, pal.trim * (0.7 + 0.3 * fbm(xy * 4.0)), pad * 0.85);
    floorLayer.glow = floorLayer.glow * (1.0 - pad) + pal.accent * padLight * 0.9;
    if (d < 5.0) floorLayer.albedo *= 0.86;
    ground = floorLayer;
  }

  // --- Border stones along the rim of raised ground
  if (w.y > 0.4 && onRamp < 0.05) {
    float width = armored ? 0.62 : 0.42;
    float across = (rise - 0.44) / width;
    if (across > 0.0 && across < 1.0) {
      vec2 dir = snappedEdgeDirection(riseDir);
      float worn = armored ? 1.0 : smoothstep(0.30, 0.44, vnoise(xy * 0.9 + 60.0) + 0.12);
      ground = blend(ground, border(across, dot(xy, vec2(-dir.y, dir.x)), dir, pal, armored), worn);
    }
  }

  // --- Ramps: broad steps between two curbs
  if (w.z > 0.02) {
    float slope = length(geomN.xy);
    vec2 dir = slope > 0.05 ? geomN.xy / slope : vec2(1.0, 0.0);
    float steps = 6.0;
    float phase = fract(z / CliffHeight * steps);
    float tread = smoothstep(0.0, 0.16, phase) * (1.0 - smoothstep(0.86, 1.0, phase) * 0.5);
    float grain = fbm(xy * 4.0);
    vec3 col = armored ? mix(pal.panelDark, pal.panelLight, 0.62) : mix(pal.stoneDark, pal.stoneLight, 0.55);
    col *= (0.74 + 0.42 * grain) * (slope > 0.08 ? mix(0.66, 1.0, tread) : 1.0);
    vec2 lean = slope > 0.08 ? -dir * (1.0 - smoothstep(0.0, 0.22, phase)) * 0.35 + dir * 0.12 : vec2(0.0);
    Surf rampLayer = Surf(col, armored ? 0.50 : 0.82, armored ? 0.30 : 0.0, lean, 0.7, vec3(0.0));
    if (slope <= 0.08 && !armored) rampLayer = flagstones(xy, pal, turfLayer, 0.6);
    // Curbs only at the sides, not across the way up and down
    float inward = length(rampDir);
    float sideways = (inward > 1e-4) ? 1.0 - abs(dot(rampDir / inward, dir)) : 0.0;
    float curb = (1.0 - smoothstep(0.24, 0.30, onRamp)) * smoothstep(0.45, 0.70, sideways) * step(0.08, slope);
    vec3 curbColor = pal.trim * (0.78 + 0.34 * grain) * (1.0 - 0.55 * lineMask(onRamp - 0.27, 0.03));
    rampLayer.albedo = mix(rampLayer.albedo, curbColor, curb);
    rampLayer.slope *= 1.0 - curb;
    if (uTheme == 3) rampLayer.albedo = mix(rampLayer.albedo, pal.turfMid, smoothstep(0.55, 0.75, grain) * 0.5);
    ground = blend(ground, rampLayer, smoothstep(0.10, 0.80, w.z + smoothstep(-0.1, 0.1, onRamp) * 0.5));
  }

  // --- Cliff faces, projected from the side they look to
  vec3 lean3 = vec3(ground.slope, 0.0);
  float aboveWater = smoothstep(-0.05, 0.10, z);
  float steepness = 1.0 - geomN.z + (armored ? 0.0 : ragged * 0.16);
  float cliff = smoothstep(0.22, 0.34, steepness) * smoothstep(0.55, 0.20, w.z) * aboveWater;
  if (cliff > 0.01) {
    vec2 side = pow(abs(geomN.xy), vec2(6.0));
    float sideX = side.x / max(side.x + side.y, 1e-6);
    vec3 faceColor = vec3(0.0);
    vec3 faceLean = vec3(0.0);
    vec3 faceGlow = vec3(0.0);
    float faceRough = 0.0;
    float faceMetal = 0.0;
    if (sideX > 0.04) {
      vec2 p = vec2(xy.y, z);
      Surf s = armored ? wallFace(p, pal) : rockFace(p, pal);
      faceColor += s.albedo * sideX;
      faceLean += vec3(0.0, s.slope) * sideX;
      faceGlow += s.glow * sideX;
      faceRough += s.rough * sideX;
      faceMetal += s.metal * sideX;
    }
    if (sideX < 0.96) {
      vec2 p = vec2(xy.x, z);
      Surf s = armored ? wallFace(p, pal) : rockFace(p + 57.0, pal);
      float sideY = 1.0 - sideX;
      faceColor += s.albedo * sideY;
      faceLean += vec3(s.slope.x, 0.0, s.slope.y) * sideY;
      faceGlow += s.glow * sideY;
      faceRough += s.rough * sideY;
      faceMetal += s.metal * sideY;
    }
    if (!armored) {
      // Plants or snow hang over the upper edge, and dirt collects at the foot
      float hang = smoothstep(0.62, 1.0, z / CliffHeight + ragged * 0.55) * (uTheme == 2 ? 0.0 : 0.85);
      faceColor = mix(faceColor, turfLayer.albedo * 0.85, hang * smoothstep(0.75, 0.40, steepness));
      faceColor = mix(faceColor, pal.soilDark * 0.8, smoothstep(0.30, 0.0, z + ragged * 0.25) * 0.55);
    }
    ground.albedo = mix(ground.albedo, faceColor, cliff);
    ground.glow = mix(ground.glow, faceGlow, cliff);
    ground.rough = mix(ground.rough, faceRough, cliff);
    ground.metal = mix(ground.metal, faceMetal, cliff);
    lean3 = mix(lean3, faceLean, cliff);
  }

  // Build grid
  float flatGround = (w.x + w.y) * (1.0 - cliff);
  if (uGridStrength > 0.001 && flatGround > 0.05) {
    vec2 toLine = abs(fract(xy + 0.5) - 0.5);
    float grid = 1.0 - smoothstep(0.0, pixelTiles * 1.25, min(toLine.x, toLine.y));
    ground.albedo = mix(ground.albedo, vec3(0.40, 0.56, 0.58), grid * uGridStrength * flatGround);
  }

  // --- Light
  vec3 along = lean3 - geomN * dot(lean3, geomN);
  vec3 N = normalize(geomN - along);
  vec3 V = normalize(uEye - vWorldPos);
  vec3 L = uTowardSun;
  float facing = dot(geomN, L);
  float shadowBias = mix(0.030, 0.110, 1.0 - max(facing, 0.0));
  float sun = (facing > 0.0)
    ? sunVisibility(uShadowMap, uLightViewProj * vec4(vWorldPos + geomN * shadowBias, 1.0))
    : 0.0;
  vec3 color = litSurface(ground.albedo, ground.rough, ground.metal, N, V, L, sun, ao, uTheme) + ground.glow;

  vec2 toBorder = min(xy, uMapSize - xy);
  color *= mix(0.55, 1.0, smoothstep(0.0, 1.5, min(toBorder.x, toBorder.y)));

  vec3 shown = pow(tonemap(color), vec3(1.0 / 2.2));
  if (uFogEnabled == 1) shown = applyFog(shown, uFogTex, xy, uMapSize);
  FragColor = vec4(shown, 1.0);
}
