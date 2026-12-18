struct Fragment {
    float4 position : SV_Position;
    float2 baseUV : TEXCOORD0;
    float2 detailUV : TEXCOORD1;
};
float2 Scroll(Fragment input, float seconds) {
    return input.detailUV + float2(0.02 * seconds, 0.0);
}
