struct Settings {
    shallow: vec4<f32>,
    deep: vec4<f32>,
    interval: f32,
    scale: f32,
}

struct Vertex {
    @builtin(position) position: vec4<f32>,
    @location(0) uv: vec2<f32>,
}

@group(0) @binding(0) var<uniform> settings: Settings;
@group(0) @binding(1) var elevation: texture_2d<f32>;
@group(0) @binding(2) var linear_sampler: sampler;

fn line_coverage(depth: f32, interval: f32) -> f32 {
    let band = depth / max(interval, 0.001);
    let width = max(fwidth(band), 0.0001);
    return 1.0 - smoothstep(0.0, width, abs(fract(band + 0.5) - 0.5));
}

@vertex
fn fullscreen(@builtin(vertex_index) index: u32) -> Vertex {
    let x = f32((index << 1u) & 2u);
    let y = f32(index & 2u);
    let position = vec4<f32>(2.0 * x - 1.0, 1.0 - 2.0 * y, 0.0, 1.0);
    return Vertex(position, vec2<f32>(x, y));
}

@fragment
fn shade(input: Vertex) -> @location(0) vec4<f32> {
    let sample_value = textureSample(elevation, linear_sampler, input.uv);
    let depth = max(0.0, sample_value.r * settings.scale);
    let base = mix(settings.shallow, settings.deep, clamp(sample_value.r, 0.0, 1.0));
    let minor = line_coverage(depth, settings.interval);
    let major = line_coverage(depth, settings.interval * 4.0);
    // Stronger strokes for the 4 × interval contours.
    let ink = max(
        0.18 * minor,
        0.56 * major,
    );
    return vec4<f32>(base.rgb * (1.0 - ink), base.a * sample_value.a);
}
