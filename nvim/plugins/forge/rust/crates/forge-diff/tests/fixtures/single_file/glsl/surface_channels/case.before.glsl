#version 450
layout(binding = 0) uniform sampler2D surface;
layout(location = 0) in vec2 uv;
layout(location = 0) out vec4 color;
void main() {
    vec4 packedMap = texture(surface, uv);
    float occlusion = packedMap.r;
    float roughness = packedMap.b;
    color = vec4(vec3(occlusion * (1.0 - roughness)), 1.0);
}
