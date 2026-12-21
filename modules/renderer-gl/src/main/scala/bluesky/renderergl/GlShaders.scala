package bluesky.renderergl

import org.lwjgl.opengl.GL33C.*

/** OpenGL 3.30 Core GLSL shaders for procedural terrain, instanced SDF entities/VFX, and smooth Fog of War. */
object GlShaders:

  val TerrainVert: String =
    """#version 330 core
      |layout(location = 0) in vec2 aUnitPos;
      |uniform vec2 uMapSize;
      |uniform vec4 uCamera;
      |uniform vec2 uViewport;
      |out vec2 vWorldPos;
      |void main() {
      |  vec2 worldPos = (aUnitPos * 0.5 + 0.5) * uMapSize;
      |  vWorldPos = worldPos;
      |  vec2 screenPx = (worldPos - uCamera.xy) * uCamera.z;
      |  vec2 ndc = vec2(
      |    (screenPx.x / uViewport.x) * 2.0 - 1.0,
      |    1.0 - (screenPx.y / uViewport.y) * 2.0
      |  );
      |  gl_Position = vec4(ndc, 0.0, 1.0);
      |}
      |""".stripMargin

  val TerrainFrag: String =
    """#version 330 core
      |in vec2 vWorldPos;
      |uniform sampler2D uTerrainTex;
      |uniform vec2 uMapSize;
      |out vec4 FragColor;
      |
      |vec4 sampleTile(ivec2 tc) {
      |  ivec2 clamped = clamp(tc, ivec2(0), ivec2(uMapSize) - ivec2(1));
      |  return texelFetch(uTerrainTex, clamped, 0);
      |}
      |
      |void main() {
      |  ivec2 tc = ivec2(floor(vWorldPos));
      |  vec2 f = fract(vWorldPos);
      |  vec4 tile = sampleTile(tc);
      |  float kind = tile.r;
      |  float elev = tile.g;
      |  float vari = (tile.b - 0.5) * 0.04;
      |  float checker = mod(float(tc.x + tc.y), 2.0);
      |
      |  vec3 col;
      |  if (kind > 0.75) {
      |    // Armored wall / cliff barrier
      |    col = vec3(0.09, 0.11, 0.15) + vec3(vari * 0.5);
      |    float border = max(abs(f.x - 0.5), abs(f.y - 0.5));
      |    if (border > 0.38) {
      |      col += vec3(0.05, 0.06, 0.08);
      |    }
      |    if (f.y < 0.12) col += vec3(0.10, 0.12, 0.15);
      |    if (f.y > 0.88) col *= 0.55;
      |  } else if (kind > 0.25) {
      |    // Ramp / unbuildable slope with traction stripes
      |    vec3 baseRamp = vec3(0.25, 0.23, 0.19) + vec3(elev * 0.08) + vec3(vari);
      |    float stripe = smoothstep(0.40, 0.52, abs(fract((f.x + f.y) * 3.0) - 0.5));
      |    col = mix(baseRamp, baseRamp + vec3(0.10, 0.09, 0.06), stripe * 0.45);
      |  } else {
      |    // Walkable ground with crisp high-ground elevation palette
      |    vec3 lowBase = mix(vec3(0.13, 0.16, 0.20), vec3(0.145, 0.18, 0.225), checker);
      |    vec3 highBase = mix(vec3(0.20, 0.245, 0.31), vec3(0.22, 0.27, 0.34), checker);
      |    col = mix(lowBase, highBase, clamp(elev * 1.8, 0.0, 1.0)) + vec3(vari);
      |  }
      |
      |  // Subtle directional cliff/wall drop shadow from north & west higher neighbors
      |  vec4 northTile = sampleTile(tc + ivec2(0, -1));
      |  vec4 westTile = sampleTile(tc + ivec2(-1, 0));
      |  float northHigher = step(0.2, northTile.g - elev) + step(0.75, northTile.r) * step(kind, 0.75);
      |  float westHigher = step(0.2, westTile.g - elev) + step(0.75, westTile.r) * step(kind, 0.75);
      |  if (northHigher > 0.5) {
      |    col *= mix(0.62, 1.0, smoothstep(0.0, 0.28, f.y));
      |  }
      |  if (westHigher > 0.5) {
      |    col *= mix(0.70, 1.0, smoothstep(0.0, 0.24, f.x));
      |  }
      |
      |  // Subtle anti-aliased tactical grid
      |  vec2 gridDist = min(f, 1.0 - f);
      |  vec2 fw = max(fwidth(vWorldPos), vec2(0.001));
      |  vec2 gridLine = 1.0 - smoothstep(vec2(0.0), fw * 1.25, gridDist);
      |  float gridAlpha = max(gridLine.x, gridLine.y) * 0.14;
      |  col = mix(col, vec3(0.32, 0.40, 0.52), gridAlpha);
      |
      |  FragColor = vec4(col, 1.0);
      |}
      |""".stripMargin

  val SpriteVert: String =
    """#version 330 core
      |layout(location = 0) in vec2 aUnitPos;
      |layout(location = 1) in vec4 aRect;
      |layout(location = 2) in vec4 aColor;
      |layout(location = 3) in vec4 aParams;
      |
      |uniform vec4 uCamera;
      |uniform vec2 uViewport;
      |uniform int uScreenSpace;
      |
      |out vec2 vLocal;
      |out vec4 vColor;
      |out vec4 vParams;
      |
      |void main() {
      |  vLocal = aUnitPos;
      |  vColor = aColor;
      |  vParams = aParams;
      |
      |  float angle = aParams.x;
      |  float c = cos(angle);
      |  float s = sin(angle);
      |  vec2 scaled = aUnitPos * aRect.zw;
      |  vec2 rotated = vec2(scaled.x * c - scaled.y * s, scaled.x * s + scaled.y * c);
      |  vec2 pos = aRect.xy + rotated;
      |
      |  vec2 screenPx = (uScreenSpace == 1) ? pos : (pos - uCamera.xy) * uCamera.z;
      |  vec2 ndc = vec2(
      |    (screenPx.x / uViewport.x) * 2.0 - 1.0,
      |    1.0 - (screenPx.y / uViewport.y) * 2.0
      |  );
      |  gl_Position = vec4(ndc, 0.0, 1.0);
      |}
      |""".stripMargin

  val SpriteFrag: String =
    """#version 330 core
      |in vec2 vLocal;
      |in vec4 vColor;
      |in vec4 vParams;
      |out vec4 FragColor;
      |
      |float sdBox(vec2 p, vec2 b) {
      |  vec2 d = abs(p) - b;
      |  return length(max(d, 0.0)) + min(max(d.x, d.y), 0.0);
      |}
      |
      |float sdRoundBox(vec2 p, vec2 b, float r) {
      |  return sdBox(p, b - vec2(r)) - r;
      |}
      |
      |float sdCircle(vec2 p, float r) {
      |  return length(p) - r;
      |}
      |
      |float sdSegment(vec2 p, vec2 a, vec2 b) {
      |  vec2 pa = p - a;
      |  vec2 ba = b - a;
      |  float h = clamp(dot(pa, ba) / max(dot(ba, ba), 1e-5), 0.0, 1.0);
      |  return length(pa - ba * h);
      |}
      |
      |float aaMask(float d, float aa) {
      |  return 1.0 - smoothstep(-aa, aa, d);
      |}
      |
      |vec4 applyBuildScaffold(vec4 base, vec2 p, float isBuildingFlag, float aa) {
      |  if (isBuildingFlag < 0.5) return base;
      |  vec2 a = abs(p);
      |  float cornerEdge = max(a.x, a.y);
      |  float nearCorner = step(0.58, min(a.x, a.y));
      |  float bracket = aaMask(abs(cornerEdge - 0.94) - 0.035, aa) * nearCorner;
      |  vec3 amber = vec3(1.0, 0.78, 0.22);
      |  return vec4(mix(base.rgb, amber, bracket), max(base.a, bracket));
      |}
      |
      |void main() {
      |  int shape = int(vParams.y + 0.5);
      |  float p1 = vParams.z;
      |  float p2 = vParams.w;
      |  vec2 p = vLocal;
      |  float aa = max(length(fwidth(p)), 0.02);
      |
      |  vec3 team = vColor.rgb;
      |  vec3 darkTeam = team * 0.52;
      |  vec3 brightTeam = min(vec3(1.0), team * 1.28 + vec3(0.10));
      |  vec3 steelDark = vec3(0.14, 0.17, 0.22);
      |  vec3 steelMid = vec3(0.28, 0.33, 0.40);
      |  vec3 steelLight = vec3(0.55, 0.63, 0.73);
      |
      |  if (shape == 0) {
      |    // SolidRect
      |    FragColor = vColor;
      |    return;
      |  }
      |  if (shape == 1) {
      |    // Ring (selection ring, waypoint, splash wave)
      |    float thick = max(p1, 0.08);
      |    float d = abs(length(p) - (1.0 - thick * 0.5)) - thick * 0.5;
      |    float m = aaMask(d, aa);
      |    if (m <= 0.005) discard;
      |    FragColor = vec4(vColor.rgb, vColor.a * m);
      |    return;
      |  }
      |  if (shape == 2) {
      |    // LineBeam (order lines & glowing weapon tracers)
      |    float edgeY = 1.0 - smoothstep(0.6, 1.0, abs(p.y));
      |    float core = 1.0 - smoothstep(0.0, 0.45, abs(p.y));
      |    vec3 c = mix(vColor.rgb, vec3(1.0, 0.98, 0.88), core * p1 * 0.85);
      |    float alpha = vColor.a * mix(edgeY, max(edgeY, core), p1);
      |    if (alpha <= 0.005) discard;
      |    FragColor = vec4(c, alpha);
      |    return;
      |  }
      |  if (shape == 14) {
      |    // SoftShadow
      |    float m = 1.0 - smoothstep(0.25, 1.0, length(p));
      |    if (m <= 0.005) discard;
      |    FragColor = vec4(vColor.rgb, vColor.a * m);
      |    return;
      |  }
      |  if (shape == 15) {
      |    // HollowRect (building selection / drag-box outline)
      |    float thick = max(p1, 0.03);
      |    float d = abs(sdBox(p, vec2(1.0 - thick * 0.5))) - thick * 0.5;
      |    float m = aaMask(d, aa);
      |    if (m <= 0.005) discard;
      |    FragColor = vec4(vColor.rgb, vColor.a * m);
      |    return;
      |  }
      |  if (shape == 3) {
      |    // MineralCrystal (3 faceted pulsing cyan shards)
      |    float pulse = 0.88 + 0.12 * sin(p2 * 3.2);
      |    float d1 = sdRoundBox(p - vec2(0.0, 0.05), vec2(0.32, 0.72), 0.08);
      |    vec2 pL = mat2(0.82, -0.57, 0.57, 0.82) * (p - vec2(-0.38, 0.12));
      |    float d2 = sdRoundBox(pL, vec2(0.22, 0.55), 0.06);
      |    vec2 pR = mat2(0.82, 0.57, -0.57, 0.82) * (p - vec2(0.38, 0.12));
      |    float d3 = sdRoundBox(pR, vec2(0.22, 0.55), 0.06);
      |    float d = min(d1, min(d2, d3));
      |    float m = aaMask(d, aa);
      |    if (m <= 0.005) discard;
      |    float ridge = smoothstep(0.25, -0.35, d) * (0.65 + 0.35 * (1.0 - abs(p.x)));
      |    vec3 c = mix(vec3(0.08, 0.45, 0.68), vec3(0.65, 0.98, 1.0), ridge) * pulse;
      |    FragColor = vec4(c, m);
      |    return;
      |  }
      |  if (shape == 4) {
      |    // GasGeyser (crater rim + glowing emerald vent)
      |    float outer = sdCircle(p, 0.88);
      |    float m = aaMask(outer, aa);
      |    if (m <= 0.005) discard;
      |    float pulse = 0.85 + 0.15 * sin(p2 * 3.6);
      |    float core = 1.0 - smoothstep(0.0, 0.62, length(p));
      |    vec3 rim = vec3(0.14, 0.22, 0.18);
      |    vec3 glow = vec3(0.32, 1.0, 0.58) * pulse;
      |    FragColor = vec4(mix(rim, glow, pow(core, 0.75)), m);
      |    return;
      |  }
      |  if (shape == 5) {
      |    // Worker (industrial utility chassis + front prongs + cargo indicator)
      |    float body = sdRoundBox(p + vec2(0.06, 0.0), vec2(0.62, 0.56), 0.20);
      |    float prongT = sdBox(p - vec2(0.55, -0.26), vec2(0.28, 0.10));
      |    float prongB = sdBox(p - vec2(0.55, 0.26), vec2(0.28, 0.10));
      |    float d = min(body, min(prongT, prongB));
      |    float m = aaMask(d, aa);
      |    if (m <= 0.005) discard;
      |    vec3 col = mix(steelMid, team, aaMask(sdRoundBox(p + vec2(0.10, 0.0), vec2(0.42, 0.38), 0.12), aa));
      |    float visor = aaMask(sdRoundBox(p - vec2(0.16, 0.0), vec2(0.14, 0.22), 0.06), aa);
      |    col = mix(col, vec3(0.95, 0.85, 0.38), visor);
      |    if (p1 > 0.5) {
      |      float cargo = aaMask(sdCircle(p - vec2(0.62, 0.0), 0.22), aa);
      |      vec3 cargoCol = (p1 > 1.5) ? vec3(0.35, 1.0, 0.58) : vec3(0.45, 0.96, 1.0);
      |      col = mix(col, cargoCol, cargo);
      |      m = max(m, cargo);
      |    }
      |    FragColor = vec4(col, m);
      |    return;
      |  }
      |  if (shape == 6) {
      |    // Marine (armored shoulders + helmet + rifle barrel)
      |    float torso = sdCircle(p, 0.62);
      |    float padT = sdCircle(p - vec2(-0.08, -0.45), 0.30);
      |    float padB = sdCircle(p - vec2(-0.08, 0.45), 0.30);
      |    float rifle = sdBox(p - vec2(0.54, 0.16), vec2(0.38, 0.09));
      |    float d = min(min(torso, rifle), min(padT, padB));
      |    float m = aaMask(d, aa);
      |    if (m <= 0.005) discard;
      |    vec3 col = mix(darkTeam, team, aaMask(torso + 0.06, aa));
      |    col = mix(col, steelLight, aaMask(rifle, aa));
      |    float helm = aaMask(sdCircle(p - vec2(0.05, 0.0), 0.34), aa);
      |    col = mix(col, brightTeam, helm * 0.85);
      |    float visor = aaMask(sdBox(p - vec2(0.24, 0.0), vec2(0.10, 0.16)), aa);
      |    col = mix(col, vec3(0.92, 0.98, 1.0), visor);
      |    FragColor = vec4(col, m);
      |    return;
      |  }
      |  if (shape == 7) {
      |    // Scout (swept delta-wing air interceptor + glowing twin thrusters)
      |    float taper = mix(0.24, 0.05, clamp((p.x + 0.45) / 1.3, 0.0, 1.0));
      |    float nose = sdSegment(p, vec2(-0.45, 0.0), vec2(0.84, 0.0)) - taper;
      |    float wingT = sdSegment(p, vec2(0.12, -0.10), vec2(-0.56, -0.82)) - 0.15;
      |    float wingB = sdSegment(p, vec2(0.12, 0.10), vec2(-0.56, 0.82)) - 0.15;
      |    float d = min(nose, min(wingT, wingB));
      |    float m = aaMask(d, aa);
      |    float pulse = 0.75 + 0.25 * sin(p2 * 14.0);
      |    float thrustT = aaMask(sdCircle(p - vec2(-0.66, -0.22), 0.16 * pulse), aa);
      |    float thrustB = aaMask(sdCircle(p - vec2(-0.66, 0.22), 0.16 * pulse), aa);
      |    float thrust = max(thrustT, thrustB);
      |    if (max(m, thrust) <= 0.005) discard;
      |    vec3 col = mix(darkTeam, team, smoothstep(0.25, -0.25, d));
      |    float cockpit = aaMask(sdRoundBox(p - vec2(0.22, 0.0), vec2(0.24, 0.11), 0.08), aa);
      |    col = mix(col, vec3(0.75, 0.96, 1.0), cockpit);
      |    col = mix(col, vec3(1.0, 0.72, 0.28), thrust);
      |    FragColor = vec4(col, max(m, thrust));
      |    return;
      |  }
      |  if (shape == 8) {
      |    // ArtilleryTank (tracked armored hull + turret + long cannon)
      |    float treadT = sdRoundBox(p - vec2(-0.04, -0.60), vec2(0.72, 0.22), 0.08);
      |    float treadB = sdRoundBox(p - vec2(-0.04, 0.60), vec2(0.72, 0.22), 0.08);
      |    float hull = sdRoundBox(p - vec2(-0.06, 0.0), vec2(0.62, 0.46), 0.10);
      |    float cannon = sdBox(p - vec2(0.52, 0.0), vec2(0.45, 0.10));
      |    float d = min(min(hull, cannon), min(treadT, treadB));
      |    float m = aaMask(d, aa);
      |    if (m <= 0.005) discard;
      |    vec3 col = steelDark;
      |    col = mix(col, darkTeam, aaMask(hull, aa));
      |    col = mix(col, steelLight, aaMask(cannon, aa));
      |    float turret = aaMask(sdCircle(p - vec2(-0.04, 0.0), 0.36), aa);
      |    col = mix(col, team, turret);
      |    float hatch = aaMask(sdCircle(p - vec2(-0.12, 0.0), 0.15), aa);
      |    col = mix(col, brightTeam, hatch);
      |    FragColor = vec4(col, m);
      |    return;
      |  }
      |  if (shape == 9) {
      |    // CommandBase (fortified octagonal bastion + pulsing radar core)
      |    float base = sdRoundBox(p, vec2(0.92, 0.92), 0.22);
      |    float m = aaMask(base, aa);
      |    if (m <= 0.005) discard;
      |    vec3 col = mix(steelDark, steelMid, aaMask(sdRoundBox(p, vec2(0.78, 0.78), 0.16), aa));
      |    float trim = aaMask(abs(sdRoundBox(p, vec2(0.84, 0.84), 0.18)) - 0.045, aa);
      |    col = mix(col, team, trim);
      |    float pad = aaMask(sdCircle(p, 0.44), aa);
      |    col = mix(col, darkTeam, pad);
      |    float pulse = 0.72 + 0.28 * sin(p2 * 3.0);
      |    float core = aaMask(sdCircle(p, 0.20), aa);
      |    col = mix(col, brightTeam * pulse, core);
      |    FragColor = applyBuildScaffold(vec4(col, vColor.a * m), p, p1, aa);
      |    return;
      |  }
      |  if (shape == 10) {
      |    // Barracks (military training bay + roof ribs)
      |    float base = sdRoundBox(p, vec2(0.92, 0.86), 0.12);
      |    float m = aaMask(base, aa);
      |    if (m <= 0.005) discard;
      |    vec3 col = mix(steelDark, darkTeam, aaMask(sdRoundBox(p, vec2(0.78, 0.72), 0.08), aa));
      |    float ribs = step(0.55, fract((p.x + 1.0) * 3.0)) * aaMask(sdBox(p, vec2(0.68, 0.48)), aa);
      |    col = mix(col, steelLight * 0.75, ribs * 0.45);
      |    float stripe = aaMask(sdBox(p - vec2(0.0, -0.58), vec2(0.70, 0.10)), aa);
      |    col = mix(col, team, stripe);
      |    float door = aaMask(sdBox(p - vec2(0.0, 0.56), vec2(0.32, 0.22)), aa);
      |    col = mix(col, vec3(0.08, 0.10, 0.14), door);
      |    FragColor = applyBuildScaffold(vec4(col, vColor.a * m), p, p1, aa);
      |    return;
      |  }
      |  if (shape == 11) {
      |    // SupplyDepot (2x2 segmented storage pad)
      |    float base = sdRoundBox(p, vec2(0.90, 0.90), 0.14);
      |    float m = aaMask(base, aa);
      |    if (m <= 0.005) discard;
      |    vec3 col = steelDark;
      |    float cell = aaMask(sdRoundBox(abs(p) - vec2(0.40, 0.40), vec2(0.30, 0.30), 0.06), aa);
      |    col = mix(col, darkTeam, cell);
      |    float lamp = aaMask(sdBox(p, vec2(0.14, 0.65)), aa) + aaMask(sdBox(p, vec2(0.65, 0.14)), aa);
      |    col = mix(col, brightTeam, clamp(lamp, 0.0, 1.0) * 0.65);
      |    FragColor = applyBuildScaffold(vec4(col, vColor.a * m), p, p1, aa);
      |    return;
      |  }
      |  if (shape == 12) {
      |    // Factory (industrial vehicle bay + forge core)
      |    float base = sdRoundBox(p, vec2(0.92, 0.92), 0.10);
      |    float m = aaMask(base, aa);
      |    if (m <= 0.005) discard;
      |    vec3 col = mix(steelDark, steelMid, aaMask(sdBox(p, vec2(0.80, 0.80)), aa));
      |    float trim = aaMask(sdBox(p - vec2(-0.52, 0.0), vec2(0.24, 0.72)), aa);
      |    col = mix(col, team, trim * 0.85);
      |    float pulse = 0.75 + 0.25 * sin(p2 * 4.5);
      |    float forge = aaMask(sdRoundBox(p - vec2(0.22, -0.10), vec2(0.34, 0.34), 0.08), aa);
      |    col = mix(col, vec3(1.0, 0.58, 0.18) * pulse, forge);
      |    FragColor = applyBuildScaffold(vec4(col, vColor.a * m), p, p1, aa);
      |    return;
      |  }
      |  if (shape == 13) {
      |    // Projectile (fiery plasma shell)
      |    float core = 1.0 - smoothstep(0.0, 0.65, length(p * vec2(0.75, 1.25)));
      |    if (core <= 0.005) discard;
      |    vec3 col = mix(vColor.rgb, vec3(1.0, 0.97, 0.82), pow(core, 1.5));
      |    FragColor = vec4(col, core);
      |    return;
      |  }
      |
      |  discard;
      |}
      |""".stripMargin

  val FogVert: String = TerrainVert

  val FogFrag: String =
    """#version 330 core
      |in vec2 vWorldPos;
      |uniform sampler2D uFogTex;
      |uniform vec2 uMapSize;
      |out vec4 FragColor;
      |
      |void main() {
      |  vec2 uv = vWorldPos / uMapSize;
      |  vec2 texel = 0.65 / uMapSize;
      |  float c = texture(uFogTex, uv).r * 0.28;
      |  float e = (
      |    texture(uFogTex, uv + vec2(texel.x, 0.0)).r +
      |    texture(uFogTex, uv - vec2(texel.x, 0.0)).r +
      |    texture(uFogTex, uv + vec2(0.0, texel.y)).r +
      |    texture(uFogTex, uv - vec2(0.0, texel.y)).r
      |  ) * 0.12;
      |  float d = (
      |    texture(uFogTex, uv + vec2(texel.x, texel.y)).r +
      |    texture(uFogTex, uv + vec2(-texel.x, texel.y)).r +
      |    texture(uFogTex, uv + vec2(texel.x, -texel.y)).r +
      |    texture(uFogTex, uv + vec2(-texel.x, -texel.y)).r
      |  ) * 0.06;
      |  float vis = clamp(c + e + d, 0.0, 1.0);
      |
      |  // 0.0 = Unexplored (0.92 alpha), 0.5 = Shroud (0.52 alpha), 1.0 = Visible (0.0 alpha)
      |  float alpha = (vis < 0.5)
      |    ? mix(0.92, 0.52, vis * 2.0)
      |    : mix(0.52, 0.0, (vis - 0.5) * 2.0);
      |  if (alpha <= 0.004) discard;
      |  FragColor = vec4(0.03, 0.04, 0.06, alpha);
      |}
      |""".stripMargin

  /** Compiles vertex + fragment sources into a linked OpenGL 3.3 program, failing fast on shader errors. */
  def compileProgram(vertexSrc: String, fragmentSrc: String, label: String): Int =
    val vs: Int = compileStage(GL_VERTEX_SHADER, vertexSrc, s"$label vertex")
    val fs: Int = compileStage(GL_FRAGMENT_SHADER, fragmentSrc, s"$label fragment")
    val program: Int = glCreateProgram()
    glAttachShader(program, vs)
    glAttachShader(program, fs)
    glLinkProgram(program)
    glDeleteShader(vs)
    glDeleteShader(fs)
    if glGetProgrami(program, GL_LINK_STATUS) == 0 then
      val log: String = glGetProgramInfoLog(program)
      glDeleteProgram(program)
      throw IllegalStateException(s"OpenGL link failed ($label): $log")
    program
  end compileProgram

  private def compileStage(stage: Int, source: String, label: String): Int =
    val shader: Int = glCreateShader(stage)
    glShaderSource(shader, source)
    glCompileShader(shader)
    if glGetShaderi(shader, GL_COMPILE_STATUS) == 0 then
      val log: String = glGetShaderInfoLog(shader)
      glDeleteShader(shader)
      throw IllegalStateException(s"OpenGL compile failed ($label): $log")
    shader
  end compileStage

end GlShaders
