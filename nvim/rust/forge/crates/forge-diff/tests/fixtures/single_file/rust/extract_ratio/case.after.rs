fn progress(position: u32, frames: u32) -> f32 {
    let fraction = ratio(frames, position);
    fraction * 100.0
}

fn ratio(frames: u32, position: u32) -> f32 {
    let total = frames.max(1);
    let cursor = position.min(total);
    cursor as f32 / total as f32
}
