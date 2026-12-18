#include "Surface.hlsli"

// Each input triangle is a patch of the coast. Adjacent patches share edge
// endpoints, so the edge factor must be independent of winding order.
struct ControlPoint
{
    float3 position : POSITION;
    float2 uv : TEXCOORD0;
};

struct Factors
{
    float edges[3] : SV_TessFactor;
    float interior : SV_InsideTessFactor;
};

struct SurfaceVertex
{
    float4 position : SV_Position;
    float2 uv : TEXCOORD0;
};

Texture2D<float> displacement : register(t2);
SamplerState coastSampler : register(s1);

float subdivisions(float3 a, float3 b)
{
    // Use a finer mesh to keep the ±1 m contour visible.
    return clamp(
        ceil(length(b - a) * 0.125),
        1.0, 24.0
    );
}

Factors coastFactors(InputPatch<ControlPoint, 3> patch)
{
    Factors result;
    result.edges[0] = subdivisions(patch[1].position, patch[2].position);
    result.edges[1] = subdivisions(patch[2].position, patch[0].position);
    result.edges[2] = subdivisions(patch[0].position, patch[1].position);
    result.interior = max(result.edges[0], max(result.edges[1], result.edges[2]));
    return result;
}

[domain("tri")]
[partitioning("fractional_even")]
[outputtopology("triangle_cw")]
[outputcontrolpoints(3)]
[patchconstantfunc("coastFactors")]
ControlPoint coastHull(InputPatch<ControlPoint, 3> patch, uint index : SV_OutputControlPointID)
{
    return patch[index];
}

[domain("tri")]
SurfaceVertex coastDomain(
    Factors factors,
    float3 weights : SV_DomainLocation,
    const OutputPatch<ControlPoint, 3> patch)
{
    float3 point = 0;
    float2 uv = 0;
    [unroll]
    for (uint i = 0; i < 3; ++i)
    {
        point += weights[i] * patch[i].position;
        uv += weights[i] * patch[i].uv;
    }

    point.z += displacement.SampleLevel(coastSampler, uv, 0) * depthScale;
    SurfaceVertex output;
    output.position = mul(float4(point, 1.0), worldToClip);
    output.uv = uv;
    return output;
}
