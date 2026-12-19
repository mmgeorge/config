float preview() { return 0.0; }
float exposure(float3 rgb) {
    float low = min(rgb.x, rgb.y);
    float high = max(rgb.x, rgb.y);
    float mid = 0.5 * (low + high);
    float intensity = mid + rgb.z;
    return intensity * 0.75;
}
