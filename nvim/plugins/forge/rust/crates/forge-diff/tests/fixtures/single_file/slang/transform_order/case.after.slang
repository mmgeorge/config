struct Axis {
    float scale;
    float shift;
    float map(float x) {
        x += shift;
        x *= scale;
        return x;
    }
}
