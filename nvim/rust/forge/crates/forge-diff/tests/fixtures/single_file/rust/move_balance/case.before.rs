fn bias(sample: i32) -> i32 {
    let shifted = sample.saturating_add(128);
    shifted.min(255)
}

fn silence() -> i32 {
    128
}

fn center(input: i32) -> i32 {
    input.saturating_sub(128)
}

fn peak(input: i32) -> i32 {
    input.saturating_abs()
}

fn render(sample: i32) -> i32 {
    bias(sample)
}
