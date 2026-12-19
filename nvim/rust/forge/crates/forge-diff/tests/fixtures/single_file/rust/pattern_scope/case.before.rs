fn scale(gain: i16, override_gain: Option<i16>) -> i16 {
    match override_gain {
        Some(gain) if gain > 0 => gain.min(16),
        Some(gain) => gain.abs(),
        None => gain,
    }
}
