@group(0) @binding(0) var<storage, read> heights: array<f32>;
@group(0) @binding(1) var<storage, read_write> slope: array<f32>;
@compute @workgroup_size(64)
fn gradient(@builtin(global_invocation_id) id: vec3u) {
    let i = id.x;
    if (i >= arrayLength(&heights)) { return; }
    if (i == 0u) { return; }
    slope[i] = heights[i] - heights[i - 1u];
}
