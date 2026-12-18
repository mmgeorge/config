struct Stroke {
    width: f32,
    feather: f32,
}
fn alpha(stroke: Stroke, distance: f32) -> f32 {
    let radius = stroke.width * 0.5;
    let edge = radius + stroke.feather;
    return 1.0 - smoothstep(radius, edge, distance);
}
fn diameter(stroke: Stroke) -> f32 { return stroke.width; }
