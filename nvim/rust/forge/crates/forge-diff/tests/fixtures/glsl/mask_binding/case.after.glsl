#version 460 core

layout(binding = 0) uniform sampler2D mapColor;
layout(binding = 3) uniform sampler2D mask;

vec4 sampleMap(vec2 uv) {
    return texture(mapColor, uv) * texture(mask, uv).r;
}
