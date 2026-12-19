#version 450
layout(location = 0) noperspective in vec3 normal;
layout(location = 1) smooth in vec3 pigment;
layout(location = 0) out vec4 color;

void main() {
    color = vec4(pigment * max(normal.z, 0.0), 1.0);
}
