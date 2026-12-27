#version 460 core
layout(location = 0) in vec3 aPos;
layout(location = 1) uniform mat4 uViewProj;

void main() {
  gl_Position = uViewProj * vec4(aPos, 1.0);
}
