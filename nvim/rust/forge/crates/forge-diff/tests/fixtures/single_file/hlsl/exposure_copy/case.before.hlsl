struct Grade {
    float contrast;
    float gain;
};
float3 Apply(float3 rgb, Grade grade) {
    if (grade.contrast != 1.0) {
        rgb = (rgb - 0.5) * grade.contrast + 0.5;
    }
    return saturate(rgb);
}
