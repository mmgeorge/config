fn intervals() -> i32 { return 20; }

fn shift(uv: vec2<f32>) -> vec2<f32> {
    let offset = 1.0 / f32(intervals());
    return uv + vec2<f32>(offset, 0.0);
}
