// Repeatable random numbers for whole-numbered points.
uint hashBits(vec2 p) {
  uvec2 q = uvec2(ivec2(p)) * uvec2(1597334673u, 3812015801u);
  uint n = (q.x ^ q.y) * 1597334673u;
  n = (n ^ (n >> 15)) * 2246822519u;
  return n ^ (n >> 13);
}

float hash21(vec2 p) {
  return float(hashBits(p) >> 8) * (1.0 / 16777215.0);
}

vec2 hash22(vec2 p) {
  uint n = hashBits(p);
  return vec2(float(n & 0xffffu), float(n >> 16)) * (1.0 / 65535.0);
}

// Smooth noise in 0..1 (x) and its slope along both axes (yz).
vec3 noised(vec2 p) {
  vec2 i = floor(p);
  vec2 f = p - i;
  vec2 u = f * f * (3.0 - 2.0 * f);
  vec2 du = 6.0 * f * (1.0 - f);
  float a = hash21(i);
  float b = hash21(i + vec2(1.0, 0.0));
  float c = hash21(i + vec2(0.0, 1.0));
  float d = hash21(i + vec2(1.0, 1.0));
  float k = a - b - c + d;
  return vec3(
    a + (b - a) * u.x + (c - a) * u.y + k * u.x * u.y,
    du * (vec2(b - a, c - a) + k * u.yx)
  );
}

float vnoise(vec2 p) {
  return noised(p).x;
}

const mat2 OctaveTurn = mat2(0.80, -0.60, 0.60, 0.80);

// Three octaves of smooth noise in 0..1 with its slope.
vec3 fbmd(vec2 p) {
  vec3 sum = vec3(0.0);
  float gain = 0.57;
  mat2 toOctave = mat2(1.0);
  for (int i = 0; i < 3; i++) {
    vec3 n = noised(toOctave * p + float(i) * vec2(17.1, 31.7));
    sum += gain * vec3(n.x, n.yz * toOctave);
    toOctave = OctaveTurn * toOctave * 2.05;
    gain *= 0.5;
  }
  return sum;
}

float fbm(vec2 p) {
  return fbmd(p).x;
}

// Irregular cells: distance to the closest border (x), direction toward it (yz) and a random number per cell (w).
vec4 cells(vec2 p) {
  vec2 i = floor(p);
  vec2 f = p - i;
  vec2 nearest = vec2(0.0);
  vec2 nearestCell = vec2(0.0);
  float best = 8.0;
  for (int y = -1; y <= 1; y++) {
    for (int x = -1; x <= 1; x++) {
      vec2 o = vec2(x, y);
      vec2 r = o + 0.12 + 0.76 * hash22(i + o) - f;
      float d = dot(r, r);
      if (d < best) {
        best = d;
        nearest = r;
        nearestCell = o;
      }
    }
  }
  float border = 8.0;
  vec2 toward = vec2(1.0, 0.0);
  for (int y = -1; y <= 1; y++) {
    for (int x = -1; x <= 1; x++) {
      vec2 o = nearestCell + vec2(x, y);
      vec2 r = o + 0.12 + 0.76 * hash22(i + o) - f;
      vec2 between = r - nearest;
      if (dot(between, between) > 1e-4) {
        vec2 dir = normalize(between);
        float d = dot(0.5 * (nearest + r), dir);
        if (d < border) {
          border = d;
          toward = dir;
        }
      }
    }
  }
  return vec4(border, toward, hash21(i + nearestCell + 57.0));
}
