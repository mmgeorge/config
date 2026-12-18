float3 unitVector(float3 v) {
    float lengthSquared = dot(v, v);
    return v * rsqrt(lengthSquared);
}
