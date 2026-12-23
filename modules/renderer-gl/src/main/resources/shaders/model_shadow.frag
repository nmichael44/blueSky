#version 460 core
in float vBuiltMargin;
flat in vec4 vTeam;

void main() {
  if (vBuiltMargin < 0.0 || vTeam.a < 1.0) discard; // unbuilt parts and placement ghosts cast no shadow
}
