float4 Composite(float4 layer, float4 canvas) {
    float coverage = layer.a;
    float3 ink = layer.rgb * coverage;
    float3 rgb = ink + canvas.rgb * (1.0 - coverage);
    float opacity = coverage + canvas.a * (1.0 - coverage);
    return float4(rgb, opacity);
}
