fn meter(sample: i32) -> i32 {
    let bars = quantize(sample);
    bars.min(12)
}

fn quantize(sample: i32) -> i32 {
    let absolute = sample.saturating_abs();
    absolute / 128
}
