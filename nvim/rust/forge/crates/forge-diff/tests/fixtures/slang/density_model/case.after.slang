interface IFog {
    float opacity(float depth);
}

struct Mist : IFog {
    float slope;
    float opacity(float distanceAlongRay) {
        return saturate(distanceAlongRay * slope);
    }
}

struct Vacuum : IFog {
    float opacity(float depth) { return 0.0; }
}
