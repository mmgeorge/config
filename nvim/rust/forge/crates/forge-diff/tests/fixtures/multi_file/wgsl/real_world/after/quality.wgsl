struct Legend {
    @align(16) measured: vec4f,
    estimated: vec4f,
    missing: vec4f,
}

@group(0) @binding(0) var input_quality: texture_2d<u32>;
@group(0) @binding(1) var output_color: texture_storage_2d<rgba8unorm, write>;
@group(1) @binding(0) var<uniform> legend: Legend;
var<private> opacity: f32 = 1.0;

fn lookup(code: u32) -> vec4f {
    switch code {
        case 1u: {
            return legend.measured;
        }
        case 2u, 3u: {
            opacity = 0.75;
            return legend.estimated;
        }
        default: {
            opacity = 0.25;
            return legend.missing;
        }
    }
}

@compute
@workgroup_size(8, 8)
fn paint(@builtin(global_invocation_id) cell: vec3u) {
    let size = min(textureDimensions(input_quality, 0), textureDimensions(output_color));
    if any(cell.xy >= size) {
        return;
    }

    let code = textureLoad(input_quality, cell.xy, 0).r;
    let color = lookup(code);
    textureStore(output_color, cell.xy, vec4f(color.rgb, color.a * opacity));
}
