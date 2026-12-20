fn preview() -> f32 { return 0.0; }
fn exposure(rgb: vec3<f32>) -> f32 {
    let low = min(rgb.x, rgb.y);
    let high = max(rgb.x, rgb.y);
    let mid = 0.5 * (low + high);
    let intensity = mid + rgb.z;
    return intensity * 0.75;
}
