#version 450 core

layout(location = 0) in vec2 uv;
layout(location = 0) out vec4 color;

layout(binding = 0) uniform sampler2D velocity;
layout(std140, binding = 1) uniform Palette {
    vec4 calm;
    vec4 rapid;
    float time;
    float density;
    float threshold;
} palette;

const float TAU = 6.28318530718;

float waveIntensity(float phase, float speed) {
    return smoothstep(
        0.4, 1.0,
        sin(TAU * (phase - palette.time * speed))
    );
}

vec3 tint(vec2 current, float speed) {
    vec3 base = mix(palette.calm.rgb, palette.rapid.rgb, min(speed, 1.0));
    if (speed <= palette.threshold) {
        return base;
    }

    vec2 heading = current / max(speed, 0.0001);
    float phase = dot(uv, heading) * palette.density;
    // The crest leads the trailing edge by 126°.
    float center = waveIntensity(phase, speed);
    float edge = waveIntensity(phase + 0.35, speed);
    return base + vec3(0.12 * center, 0.16 * center, 0.08 * edge);
}

void main() {
    vec4 field = texture(velocity, uv);
    if (field.a <= 0.0) {
        discard;
    }

    vec2 current = field.rg * 2.0 - 1.0;
    float speed = length(current);
    color = vec4(tint(current, speed), field.a);
}
