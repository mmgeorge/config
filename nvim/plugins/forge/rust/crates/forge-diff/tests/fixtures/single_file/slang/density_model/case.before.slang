interface IFog {
    float opacity(float depth);
}

struct Mist : IFog {
    float slope;
    float opacity(float depth) {
        return saturate(depth * slope);
    }
}

struct Vacuum : IFog {
    float opacity(float depth) { return 0.0; }
}
