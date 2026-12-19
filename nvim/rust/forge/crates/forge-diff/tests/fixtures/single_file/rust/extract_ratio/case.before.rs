fn progress(position: u32, frames: u32) -> f32 {
    let total = frames.max(1);
    let cursor = position.min(total);
    let fraction = cursor as f32 / total as f32;
    fraction * 100.0
}
