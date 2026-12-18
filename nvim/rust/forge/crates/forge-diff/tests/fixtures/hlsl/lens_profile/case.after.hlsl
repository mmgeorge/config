float2 Warp(float2 texel, float coefficient) {
    float2 offset = texel - 0.5;
    float radius = dot(offset, offset);
    float stretch = 1.0 + coefficient * radius * radius;
    return 0.5 + offset * stretch;
}
