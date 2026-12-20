struct Axis {
    float scale;
    float shift;
    float map(float x) {
        x *= scale;
        x += shift;
        return x;
    }
}
