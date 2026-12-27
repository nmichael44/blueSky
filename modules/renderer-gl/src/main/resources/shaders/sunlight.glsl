// Light shared by the terrain and everything standing on it. Themes: 0=Frontier, 1=Emerald, 2=Volcanic, 3=Alpine.
const vec3 SunColors[4] = vec3[4](
  vec3(1.52, 1.32, 1.05), vec3(1.72, 1.54, 1.20), vec3(1.34, 1.02, 0.80), vec3(1.26, 1.23, 1.18)
);
const vec3 SkyColors[4] = vec3[4](
  vec3(0.25, 0.30, 0.40), vec3(0.21, 0.30, 0.40), vec3(0.23, 0.19, 0.24), vec3(0.25, 0.33, 0.46)
);
const vec3 BounceColors[4] = vec3[4](
  vec3(0.17, 0.13, 0.09), vec3(0.12, 0.14, 0.08), vec3(0.20, 0.09, 0.05), vec3(0.18, 0.21, 0.26)
);

vec3 tonemap(vec3 c) {
  return clamp(c * (2.51 * c + 0.03) / (c * (2.43 * c + 0.59) + 0.14), 0.0, 1.0);
}

// Light from the sky above and the ground below
vec3 ambientLight(vec3 N, int theme) {
  return mix(BounceColors[theme], SkyColors[theme], N.z * 0.5 + 0.5);
}

// Sunlit color of a surface; `sun` is the unshadowed share and `ao` how open to the sky the point is.
vec3 litSurface(vec3 albedo, float roughness, float metallic, vec3 N, vec3 V, vec3 L, float sun, float ao, int theme) {
  vec3 H = normalize(L + V);
  float NdotL = max(dot(N, L), 0.0);
  float NdotV = max(dot(N, V), 1e-3);
  float NdotH = max(dot(N, H), 0.0);
  float rough = clamp(roughness, 0.16, 1.0);

  vec3 F0 = mix(vec3(0.04), albedo, metallic);
  vec3 diffuse = albedo * (1.0 - metallic);
  float a2 = pow(rough, 4.0);
  float denom = NdotH * NdotH * (a2 - 1.0) + 1.0;
  float k = (rough + 1.0) * (rough + 1.0) / 8.0;
  float visibility = 0.25 / ((NdotL * (1.0 - k) + k) * (NdotV * (1.0 - k) + k));
  vec3 fresnel = F0 + (1.0 - F0) * pow(1.0 - max(dot(V, H), 0.0), 5.0);
  vec3 highlight = fresnel * (a2 / (denom * denom)) * visibility;

  vec3 reflected = ambientLight(reflect(-V, N), theme);
  return (diffuse + highlight) * SunColors[theme] * NdotL * sun
    + (diffuse * ambientLight(N, theme) + F0 * reflected * (1.0 - rough * 0.6)) * ao;
}
