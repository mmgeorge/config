#include "Surface.hlsli"

Texture2D<float2> survey : register(t0);
RWStructuredBuffer<Tile> summaries : register(u0);
RWByteAddressBuffer totals : register(u1);
groupshared Tile scratch[CELL_COUNT];

Tile combine(Tile left, Tile right)
{
    if (!left.count) return right;
    if (!right.count) return left;

    Tile result;
    result.minimum = min(left.minimum, right.minimum);
    result.maximum = max(left.maximum, right.maximum);
    result.total = left.total + right.total;
    result.count = left.count + right.count;
    return result;
}

Tile readCell(uint2 position)
{
    Tile result = (Tile)0;
    if (any(position >= dimensions)) return result;
    float2 cell = survey.Load(int3(position, 0));
    if (!(cell.y > alphaCutoff)) return result;

    result.minimum = cell.x;
    result.maximum = cell.x;
    result.total = cell.x;
    result.count = 1;
    return result;
}

void writeSummary(uint2 tile, Tile summary)
{
    uint width = (dimensions.x + GROUP_SIDE - 1) / GROUP_SIDE;
    summaries[tile.y * width + tile.x] = summary;
    uint previous;
    totals.InterlockedAdd(0, summary.count, previous);
}

// Even the unused lanes in an edge tile must reach every barrier.
[numthreads(GROUP_SIDE, GROUP_SIDE, 1)]
void reduceTile(
    uint3 cell : SV_DispatchThreadID,
    uint3 tile : SV_GroupID,
    uint lane : SV_GroupIndex)
{
    scratch[lane] = readCell(cell.xy);
    GroupMemoryBarrierWithGroupSync();

    [unroll]
    for (uint stride = CELL_COUNT / 2; stride > 0; stride >>= 1)
    {
        if (lane < stride)
        {
            scratch[lane] = combine(scratch[lane], scratch[lane + stride]);
        }
        GroupMemoryBarrierWithGroupSync();
    }

    if (lane == 0) writeSummary(tile.xy, scratch[0]);
}
