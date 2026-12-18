fn shade(base: vec3f, highlights: vec3f, weight: f32) -> vec3f {
    let blend = clamp(weight, 0.0, 1.0);
    let result = mix(base, highlights, blend);
    return saturate(result);
}
