#include "Surface.hlsli"

Texture2D<float2> survey : register(t0);
Texture2D<float4> ramp : register(t1);
SamplerState linearClamp : register(s0);

struct Vertex
{
    float2 point : POSITION;
    float2 uv : TEXCOORD0;
    uint region : REGION;
};

struct Fragment
{
    float4 position : SV_Position;
    centroid float2 uv : TEXCOORD0;
    nointerpolation uint region : REGION;
};

struct Output
{
    float4 color : SV_Target0;
    uint region : SV_Target1;
};

Fragment mapVertex(Vertex input)
{
    Fragment output;
    output.position = mul(float4(input.point, 0, 1), worldToClip);
    output.uv = input.uv;
    output.region = input.region;
    return output;
}

// Expand selected vertices into screen-space flags for the inspection overlay.
[maxvertexcount(3)]
void flagGeometry(point Fragment input[1], inout TriangleStream<Fragment> stream)
{
    const float2 corners[3] = { float2(0, 0), float2(0, 16), float2(10, 9) };
    [unroll]
    for (uint i = 0; i < 3; ++i)
    {
        Fragment output = input[0];
        output.position.xy += 2.0 * corners[i] * output.position.w / dimensions;
        stream.Append(output);
    }
    stream.RestartStrip();
}

float4 depthColor(float amount)
{
#ifdef USE_RAMP
    return ramp.Sample(linearClamp, float2(saturate(amount), 0.5));
#else
    return lerp(shallowColor, deepColor, amount);
#endif
}

Output mapPixel(Fragment input)
{
    float2 cell = survey.Sample(linearClamp, input.uv);
    clip(cell.y - alphaCutoff);

    Output output;
    output.color = depthColor(normalizeDepth(cell.x));
    output.color.a *= saturate(cell.y);
    output.region = input.region;
    return output;
}
