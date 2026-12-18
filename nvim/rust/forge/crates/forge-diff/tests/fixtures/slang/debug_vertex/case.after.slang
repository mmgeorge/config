struct RasterInput {
    float4 position : SV_Position;
    float2 texel : TEXCOORD0;
    nointerpolation uint tile : TEXCOORD1;
    float4 tint : COLOR0;
};

float4 preview(RasterInput input) {
    return input.tint * input.texel.x;
}
