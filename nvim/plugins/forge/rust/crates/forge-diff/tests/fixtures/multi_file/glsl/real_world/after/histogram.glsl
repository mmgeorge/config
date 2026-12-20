#version 460 core

#define TILE_WIDTH 8
#define BINS (TILE_WIDTH * TILE_WIDTH)
#define LAST_BIN (BINS - 1)

layout(local_size_x = TILE_WIDTH, local_size_y = TILE_WIDTH) in;
layout(rg32f, binding = 0) uniform readonly image2D levels;

layout(std430, binding = 1) buffer Histogram {
    uint valid;
    uint counts[];
} histogram;

layout(location = 0) uniform vec2 limits;
shared uint localCounts[BINS];

uint classify(in float level, out bool outside) {
    outside = level < limits.x || level > limits.y;
    float position = (level - limits.x) / max(0.0001, limits.y - limits.x);
    return uint(clamp(floor(position * float(BINS)), 0.0, float(LAST_BIN)));
}

void countPixel(ivec2 pixel) {
    if (any(greaterThanEqual(pixel, imageSize(levels)))) return;

    vec2 reading = imageLoad(levels, pixel).rg;
    bool outside;
    uint bucket = classify(reading.x, outside);
    if (!outside && reading.y >= 0.5) {
        atomicAdd(localCounts[bucket], 1u);
    }
}

void main() {
    uint lane = gl_LocalInvocationIndex;
    localCounts[lane] = 0u;
    barrier();

    countPixel(ivec2(gl_GlobalInvocationID.xy));
    barrier();
    uint count = localCounts[lane];
    if (count > 0u) {
        atomicAdd(histogram.counts[lane], count);
        atomicAdd(histogram.valid, count);
    }
}
