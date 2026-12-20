struct Input {
    @location(0) @interpolate(perspective, centroid) uv: vec2<f32>,
    @location(1) @interpolate(perspective, center) tint: vec3<f32>,
}

@fragment fn main(input: Input) -> @location(0) vec4<f32> {
    return vec4<f32>(input.tint * input.uv.x, 1.0);
}
