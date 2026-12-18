interface IColor {
    float3 color();
}

struct Pigment : IColor {
    float4 rgba;
    float3 color() { return rgba.rgb; }
}
