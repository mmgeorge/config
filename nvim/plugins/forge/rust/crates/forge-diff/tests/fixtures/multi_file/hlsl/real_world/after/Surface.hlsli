#ifndef NORTH_SOUND_SURFACE
#define NORTH_SOUND_SURFACE

#define GROUP_SIDE 8u
#define CELL_COUNT (GROUP_SIDE * GROUP_SIDE)

typedef float2 Coordinate;

struct SamplePoint
{
    Coordinate position;
    float height;
    float confidence;
};

struct Tile
{
    float minimum;
    float maximum;
    float total;
    uint count;
};

cbuffer ChartSettings : register(b0, space0)
{
    row_major float4x4 worldToClip;
    float4 shallowColor;
    float4 deepColor;
    uint2 dimensions;
    float depthScale;
    float alphaCutoff;
};

float normalizeDepth(float depth)
{
    return saturate(depth / max(depthScale, 0.001));
}

float weightedDepth(SamplePoint point)
{
    return normalizeDepth(point.height) * saturate(point.confidence);
}

#endif
