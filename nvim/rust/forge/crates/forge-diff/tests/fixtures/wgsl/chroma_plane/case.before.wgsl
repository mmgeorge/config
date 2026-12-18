@group(0) @binding(0) var luminance: texture_2d<f32>;
@group(0) @binding(1) var chroma: texture_2d<f32>;
@group(0) @binding(2) var linearSampler: sampler;
fn readYuv(uv: vec2f) -> vec3f {
    let y = textureSampleLevel(luminance, linearSampler, uv, 0.0).r;
    let cbcr = textureSampleLevel(chroma, linearSampler, uv, 0.0).rg;
    return vec3f(y, cbcr);
}
