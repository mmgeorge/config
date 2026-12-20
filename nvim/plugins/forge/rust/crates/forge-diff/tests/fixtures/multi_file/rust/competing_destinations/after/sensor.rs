pub fn decode(raw: i16) -> i32 {
    i32::from(raw)
}

pub fn tenths(value: i32) -> i32 {
    value.saturating_mul(10)
}
