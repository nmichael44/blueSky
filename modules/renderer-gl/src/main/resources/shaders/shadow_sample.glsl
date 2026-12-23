// Fraction of sunlight reaching a point given in light clip space: a 5x5 filter for soft edges.
//
// The 25 one-texel-apart lookups of that filter overlap, because each one already blends 2x2 texels in hardware.
// Together they cover 6x6 texels with weights (1-f, 1, 1, 1, 1, f) per axis, f being the position between two texels.
// Placing 9 lookups between those texels, one per 2x2 group, gives the same sum.
float sunVisibility(sampler2DShadow shadowMap, vec4 lightClip) {
  vec3 p = lightClip.xyz * 0.5 + 0.5;
  vec2 size = vec2(textureSize(shadowMap, 0));
  vec2 t = p.xy * size - 0.5;
  vec2 f = fract(t);
  vec2 center = floor(t) + 0.5;

  // Total weight of each pair of texels, and the lookup position that splits it correctly between the two
  vec2 w0 = 2.0 - f;
  vec2 w2 = 1.0 + f; // the middle pair always weighs 2
  vec2 texel = 1.0 / size;
  vec2 p0 = (center - 2.0 + 1.0 / w0) * texel;
  vec2 p1 = (center + 0.5) * texel;
  vec2 p2 = (center + 2.0 + f / w2) * texel;

  float row0 = w0.x * texture(shadowMap, vec3(p0.x, p0.y, p.z))
    + 2.0 * texture(shadowMap, vec3(p1.x, p0.y, p.z))
    + w2.x * texture(shadowMap, vec3(p2.x, p0.y, p.z));
  float row1 = w0.x * texture(shadowMap, vec3(p0.x, p1.y, p.z))
    + 2.0 * texture(shadowMap, vec3(p1.x, p1.y, p.z))
    + w2.x * texture(shadowMap, vec3(p2.x, p1.y, p.z));
  float row2 = w0.x * texture(shadowMap, vec3(p0.x, p2.y, p.z))
    + 2.0 * texture(shadowMap, vec3(p1.x, p2.y, p.z))
    + w2.x * texture(shadowMap, vec3(p2.x, p2.y, p.z));
  return (w0.y * row0 + 2.0 * row1 + w2.y * row2) * (1.0 / 25.0);
}
