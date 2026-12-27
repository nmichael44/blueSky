float sdBox(vec2 p, vec2 b) {
  vec2 d = abs(p) - b;
  return length(max(d, 0.0)) + min(max(d.x, d.y), 0.0);
}

float aaMask(float d, float aa) {
  return 1.0 - smoothstep(-aa, aa, d);
}

// Evaluates the analytical SDF shape color; returns vec4(0.0) when the fragment should be discarded.
vec4 evalSpriteShape(vec2 p, vec4 color, vec4 params, vec2 halfSize) {
  int shape = int(params.z + 0.5);
  float p1 = params.w;
  float aa = max(length(fwidth(p)), 0.02);
  // Un-normalized local position (world tiles or screen px) so strokes stay uniform on non-square quads.
  // Derivatives are taken here, outside the per-shape switch, so they are well defined.
  vec2 pScaled = p * halfSize;
  float aaScaled = max(length(fwidth(pScaled)) * 0.5, 1e-4);

  switch (shape) {
    case 0: {
      // SolidRect
      return color;
    }
    case 1: {
      // Ring (selection ring, waypoint, splash wave)
      float thick = max(p1, 0.08);
      float d = abs(length(p) - (1.0 - thick * 0.5)) - thick * 0.5;
      float m = aaMask(d, aa);
      return (m <= 0.005) ? vec4(0.0) : vec4(color.rgb, color.a * m);
    }
    case 2: {
      // LineBeam (order lines & glowing weapon tracers)
      float edgeY = 1.0 - smoothstep(0.6, 1.0, abs(p.y));
      float core = 1.0 - smoothstep(0.0, 0.45, abs(p.y));
      vec3 c = mix(color.rgb, vec3(1.0, 0.98, 0.88), core * p1 * 0.85);
      float alpha = color.a * mix(edgeY, max(edgeY, core), p1);
      return (alpha <= 0.005) ? vec4(0.0) : vec4(c, alpha);
    }
    case 3: {
      // Projectile (fiery plasma shell)
      float core = 1.0 - smoothstep(0.0, 0.65, length(p * vec2(0.75, 1.25)));
      if (core <= 0.005) return vec4(0.0);
      vec3 col = mix(color.rgb, vec3(1.0, 0.97, 0.82), pow(core, 1.5));
      return vec4(col, core);
    }
    case 4: {
      // HollowRect (building selection / drag-box).
      // p1 = stroke width in the batch's units (world tiles or screen px), uniform on all four sides.
      float thick = min(max(p1, 1e-3), min(halfSize.x, halfSize.y));
      float d = abs(sdBox(pScaled, halfSize - vec2(thick * 0.5))) - thick * 0.5;
      float m = aaMask(d, aaScaled);
      return (m <= 0.005) ? vec4(0.0) : vec4(color.rgb, color.a * m);
    }
    default: {
      return vec4(0.0);
    }
  }
}
