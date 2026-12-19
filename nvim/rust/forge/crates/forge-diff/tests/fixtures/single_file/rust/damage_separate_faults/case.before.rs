const FADE_MS: u32 = 10;

fn gain(level: f32) -> f32 {
    level.clamp(, 1.0)
}

fn peak(samples: &[i16]) -> i16 {
    samples.iter().copied().max().unwrap_or(0)
}

fn quiet(peak: i16) -> bool {
    peak <
}
