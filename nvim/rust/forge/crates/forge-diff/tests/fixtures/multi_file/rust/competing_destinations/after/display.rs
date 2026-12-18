pub fn clamp(value: i32) -> i32 {
    value.clamp(0, 255)
}

pub fn tenths(value: i32) -> i32 {
    value.saturating_mul(10)
}
