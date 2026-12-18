#version 460 core

// Geometry stage for a diagnostic layer of flow vectors.
layout(points) in;
layout(line_strip, max_vertices = 5) out;

layout(location = 0) in vec2 current[];
layout(location = 0) out float speed;
layout(location = 1) uniform vec2 pixelSize;
layout(location = 2) uniform float magnification;

void emitPoint(vec4 center,
               vec2 offset,
               float magnitude) {
    speed = magnitude;
    gl_Position = center + vec4(offset * pixelSize * center.w, 0.0, 0.0);
    EmitVertex();
}

void main() {
    vec2 flow = current[0];
    float magnitude = length(flow);
    if (magnitude < 0.001)
        return;

    vec4 center = gl_in[0].gl_Position;
    vec2 direction = flow / magnitude;
    vec2 normal = vec2(-direction.y, direction.x);
    vec2 tip = direction * clamp(magnitude * magnification, 5.0, 32.0);
    vec2 wing = tip - direction * 4.0;

    emitPoint(center, vec2(0.0), magnitude);
    emitPoint(center, tip, magnitude);
    EndPrimitive();

    emitPoint(center, wing - normal * 2.0, magnitude);
    emitPoint(center, tip, magnitude);
    emitPoint(center, wing + normal * 2.0, magnitude);
    EndPrimitive();
}
