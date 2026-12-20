float3 unitVector(float3 v) {
    float lengthSquared = dot(v, v);
    if (lengthSquared == 0.0) {
        return float3(0.0, 0.0, 1.0);
    }
    return v * rsqrt(lengthSquared);
}
