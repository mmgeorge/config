#version 460 core

layout(location = 0) in Marker {
    vec2 local;
    float altitude;
    flat uint id;
} marker;

layout(location = 0) out vec4 color;
layout(location = 1) out uint selection;

struct Band {
    vec3 tint;
    float start;
};

layout(std140, binding = 1) uniform Legend {
    Band bands[4];
    vec3 selectionColor;
    uint selected;
} legend;

vec3 lookup(float height);
vec3 lookup(float height, uint id);

void main() {
    float radius = length(marker.local);
    float edge = max(fwidth(radius), 0.001);
    float alpha = 1.0 - smoothstep(1.0 - edge, 1.0, radius);
    if (alpha < 0.01) discard;

    color = vec4(lookup(marker.altitude, marker.id), alpha);
    selection = marker.id;
}

vec3 lookup(float height) {
    vec3 tint = legend.bands[0].tint;
    for (int i = 1; i < 4; ++i) {
        Band band = legend.bands[i];
        if (height >= band.start) tint = band.tint;
    }
    return tint;
}

vec3 lookup(float height, uint id) {
    vec3 tint = lookup(height);
    return id == legend.selected ? mix(tint, legend.selectionColor, 0.75) : tint;
}
