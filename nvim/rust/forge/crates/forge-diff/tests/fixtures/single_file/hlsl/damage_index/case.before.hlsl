static const uint sampleCount = 10;
StructuredBuffer<float> taps : register(t0);

float contrast(uint index) {
    uint next = (index + 1) % sampleCount;
    return taps[index] - taps[next;
}
