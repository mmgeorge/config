static const int steps = 20;

float quantize(float4 pixel)
{
    float light = dot(pixel.rgb, float3(0.21, 0.72, 0.07));
    return floor(light * steps) / steps;
}
