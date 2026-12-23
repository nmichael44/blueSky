#version 460 core
in vec2 vLocal;
in vec4 vColor;
in vec4 vParams;
flat in vec2 vHalfSize;
out vec4 FragColor;

float sdBox(vec2 p, vec2 b) {
  vec2 d = abs(p) - b;
  return length(max(d, 0.0)) + min(max(d.x, d.y), 0.0);
}

float aaMask(float d, float aa) {
  return 1.0 - smoothstep(-aa, aa, d);
}

void main() {
  int shape = int(vParams.y + 0.5);
  float p1 = vParams.z;
  vec2 p = vLocal;
  float aa = max(length(fwidth(p)), 0.02);
  // Un-normalized local position (world tiles or screen px) so strokes stay uniform on non-square quads.
  // Derivatives are taken here, outside the per-shape switch, so they are well defined.
  vec2 pScaled = p * vHalfSize;
  float aaScaled = max(length(fwidth(pScaled)) * 0.5, 1e-4);

  switch (shape) {
    case 0: {
      // SolidRect
      FragColor = vColor;
      return;
    }
    case 1: {
      // Ring (selection ring, waypoint, splash wave)
      float thick = max(p1, 0.08);
      float d = abs(length(p) - (1.0 - thick * 0.5)) - thick * 0.5;
      float m = aaMask(d, aa);
      if (m <= 0.005) discard;
      FragColor = vec4(vColor.rgb, vColor.a * m);
      return;
    }
    case 2: {
      // LineBeam (order lines & glowing weapon tracers)
      float edgeY = 1.0 - smoothstep(0.6, 1.0, abs(p.y));
      float core = 1.0 - smoothstep(0.0, 0.45, abs(p.y));
      vec3 c = mix(vColor.rgb, vec3(1.0, 0.98, 0.88), core * p1 * 0.85);
      float alpha = vColor.a * mix(edgeY, max(edgeY, core), p1);
      if (alpha <= 0.005) discard;
      FragColor = vec4(c, alpha);
      return;
    }
    case 3: {
      // Projectile (fiery plasma shell)
      float core = 1.0 - smoothstep(0.0, 0.65, length(p * vec2(0.75, 1.25)));
      if (core <= 0.005) discard;
      vec3 col = mix(vColor.rgb, vec3(1.0, 0.97, 0.82), pow(core, 1.5));
      FragColor = vec4(col, core);
      return;
    }
    case 4: {
      // HollowRect (building selection / drag-box).
      // p1 = stroke width in the batch's units (world tiles or screen px), uniform on all four sides.
      float thick = min(max(p1, 1e-3), min(vHalfSize.x, vHalfSize.y));
      float d = abs(sdBox(pScaled, vHalfSize - vec2(thick * 0.5))) - thick * 0.5;
      float m = aaMask(d, aaScaled);
      if (m <= 0.005) discard;
      FragColor = vec4(vColor.rgb, vColor.a * m);
      return;
    }
    default: {
      discard;
    }
  }
}
