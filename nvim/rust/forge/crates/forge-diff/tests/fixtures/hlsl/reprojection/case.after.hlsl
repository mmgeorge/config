cbuffer Camera : register(b2) {
    float4x4 current;
    float4x4 inverseView;
    // Used for temporal reprojection.
    float4x4 previous;
    float2 jitter;
};
