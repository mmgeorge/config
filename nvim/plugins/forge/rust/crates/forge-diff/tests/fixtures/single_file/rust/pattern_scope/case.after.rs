fn scale(gain: i16, override_gain: Option<i16>) -> i16 {
    match override_gain {
        Some(level) if level > 0 => level.min(16),
        Some(gain) => gain.abs(),
        None => gain,
    }
}
