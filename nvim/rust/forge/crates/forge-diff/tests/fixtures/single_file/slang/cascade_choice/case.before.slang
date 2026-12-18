struct Cascades {
    float4 bounds;
    uint selectLayer(float distanceToEye) {
        if (distanceToEye < bounds.x) return 0;
        if (distanceToEye < bounds.y) return 1;
        return 2;
    }
}
