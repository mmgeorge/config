const FADE_MS: u32 = 20;

fn normalize(value: i16) -> f32 {
    f32::from(value) / 32768.0
}

fn audible(value: i16) -> bool {
    value != 0
}
