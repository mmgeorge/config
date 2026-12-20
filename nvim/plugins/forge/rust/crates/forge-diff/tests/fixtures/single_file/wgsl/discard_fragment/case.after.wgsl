@fragment
fn tint(@location(0) ink: vec4f) -> @location(0) vec4f {
    return vec4f(ink.rgb * ink.a, ink.a);
}
