float4 Shade(float3 world, float4 tint, float2 limits) {
    clip(world.z - limits.x);
    clip(limits.y - world.z);
    clip(tint.a - 0.01);
    return tint;
}
