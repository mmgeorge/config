fn silence() -> i32 {
    128
}

fn center(input: i32) -> i32 {
    input.saturating_sub(128)
}

fn peak(input: i32) -> i32 {
    input.saturating_abs()
}

fn to_byte(sample: i32) -> i32 {
    let shifted = sample.saturating_add(128);
    shifted.clamp(0, 255)
}

fn render(sample: i32) -> i32 {
    to_byte(sample)
}
