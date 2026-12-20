import observation;

namespace Chart
{
    struct Palette
    {
        float4 normal;
        float4 watch;
        float4 flood;
        float4 missing;

        float4 colorFor(Condition state)
        {
            switch (state)
            {
            case Condition.Normal: return normal;
            case Condition.Watch: return watch;
            case Condition.Flood: return flood;
            case Condition.Rising: return lerp(normal, watch, 0.5);
            default: return missing;
            }
        }
    };

    struct View
    {
        float4x4 worldToClip;
        float2 pixelSize;
        HeightScale scale;
        Palette palette;
    };
}

struct Marker
{
    float4 position : SV_Position;
    float2 local : TEXCOORD0;
    float4 tint : COLOR0;
    nointerpolation StationId station : TEXCOORD1;
};

struct Pixel
{
    float4 color : SV_Target0;
    uint station : SV_Target1;
};

ParameterBlock<Chart::View> view;
StructuredBuffer<Observation> observations;

[shader("vertex")]
Marker stationVertex(uint vertex : SV_VertexID, uint instance : SV_InstanceID)
{
    Observation reading = observations[instance];
    float2 corner = float2(vertex & 1u, vertex >> 1u) * 2.0 - 1.0;
    float radius = lerp(4.0, 12.0, project(view.scale, reading));

    Marker result;
    result.position = mul(view.worldToClip, float4(reading.position, 0.0, 1.0));
    result.position.xy += radius * view.pixelSize * corner * result.position.w;
    result.local = corner;
    result.tint = view.palette.colorFor(reading.condition());
    result.station = reading.station;
    return result;
}

float discCoverage(float2 local)
{
    float radius = length(local);
    float edge = max(fwidth(radius), 0.001);
    float coverage = 1.0 - smoothstep(1.0 - edge, 1.0, radius);
    return coverage;
}

[shader("fragment")]
Pixel stationPixel(Marker input)
{
    float coverage = discCoverage(input.local);
    clip(coverage - 0.02);

    Pixel output;
    output.color = float4(input.tint.rgb, coverage * input.tint.a);
    output.station = input.station;
    return output;
}
