// Fraction of sunlight reaching a point given in light clip space: 5x5 filtered lookup for soft edges.
float sunVisibility(sampler2DShadow shadowMap, vec4 lightClip) {
  vec3 p = lightClip.xyz * 0.5 + 0.5;
  vec2 texel = 1.0 / vec2(textureSize(shadowMap, 0));
  float lit = 0.0;
  for (int y = -2; y <= 2; y++) {
    for (int x = -2; x <= 2; x++) {
      lit += texture(shadowMap, vec3(p.xy + vec2(x, y) * texel, p.z));
    }
  }
  return lit / 25.0;
}
