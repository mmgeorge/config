#version 450
uniform sampler2D depthMap;
float nearestDepth(vec2 uv) {
    float depth = texture(depthMap, uv).r;
    depth = min(depth, textureOffset(depthMap, uv, ivec2(-1, 0)).r);
    depth = min(depth, textureOffset(depthMap, uv, ivec2(1, 0)).r);
    return depth;
}
