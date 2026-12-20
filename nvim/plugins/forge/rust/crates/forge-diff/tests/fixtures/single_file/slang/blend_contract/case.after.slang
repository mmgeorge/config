interface IColor {
    float3 color();
}
interface ICoverage {
    float coverage();
}

struct Pigment : IColor, ICoverage {
    float4 rgba;
    float3 color() { return rgba.rgb; }
    float coverage() { return rgba.a; }
}
