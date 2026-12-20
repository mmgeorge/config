fn clip_left(sample: i32) -> i32 {
    let scaled = sample.saturating_mul(2);
    scaled.clamp(-120, 119)
}

fn muted(sample: i32) -> bool {
    sample == 0
}

fn clip_right(sample: i32) -> i32 {
    let scaled = sample.saturating_mul(2);
    scaled.clamp(-110, 109)
}
