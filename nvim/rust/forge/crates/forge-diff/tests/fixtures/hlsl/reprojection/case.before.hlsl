cbuffer Camera : register(b2) {
    float4x4 current;
    // Used for temporal reprojection.
    float4x4 previous;
    float4x4 inverseView;
    float2 jitter;
};
