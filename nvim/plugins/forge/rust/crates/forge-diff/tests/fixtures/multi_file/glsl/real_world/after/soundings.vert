#version 460 core

layout(location = 0) in vec2 corner;
layout(location = 1) in vec2 station;
layout(location = 2) in float level;
layout(location = 3) in uint identifier;

layout(std140, binding = 0) uniform Camera {
    mat4 worldToClip;
    vec2 pixelSize;
    float radius;
} camera;

layout(location = 0) out Marker {
    vec2 local;
    float waterLevel;
    flat uint id;
} marker;

invariant gl_Position;

void main() {
    vec4 center = camera.worldToClip * vec4(station, 0.0, 1.0);
    vec2 offset = corner * camera.pixelSize * camera.radius;
    gl_Position = center + vec4(offset * center.w, 0.0, 0.0);
    marker.local = corner;
    marker.waterLevel = level;
    marker.id = identifier;
}
