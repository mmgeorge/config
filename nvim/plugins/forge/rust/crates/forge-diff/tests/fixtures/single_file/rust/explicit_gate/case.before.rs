macro_rules! clipped {
    ($value:expr) => { $value.clamp(-128, 127) };
}

fn lower(signal: i32) -> i32 {
    clipped!(signal)
}

fn upper(signal: i32) -> i32 {
    clipped!(signal)
}
