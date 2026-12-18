RWStructuredBuffer<float> energy : register(u0);
cbuffer Grid : register(b0) {
    uint width;
    uint height;
};
[numthreads(16, 8, 1)]
void Damp(uint3 id : SV_DispatchThreadID) {
    if (id.x >= width || id.y >= height) return;
    energy[id.y * width + id.x] *= 0.95;
}
