fn meter(sample: i32) -> i32 {
    let magnitude = sample.saturating_abs();
    let bars = magnitude / 128;
    bars.min(12)
}
