fn clip(sample: i32) -> i32 {
    let scaled = sample.saturating_mul(2);
    scaled.clamp(-128, 127)
}

fn muted(sample: i32) -> bool {
    sample == 0
}
