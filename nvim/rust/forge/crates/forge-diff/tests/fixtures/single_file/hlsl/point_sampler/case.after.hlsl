Texture2D<float4> albedo : register(t0);
Texture2D<float> mask : register(t1);
SamplerState linearFilter : register(s0);
SamplerState nearestFilter : register(s1);

float4 Paint(float2 uv : TEXCOORD0) : SV_Target {
    float4 color = albedo.Sample(linearFilter, uv);
    color.a *= mask.Sample(nearestFilter, uv);
    return color;
}
