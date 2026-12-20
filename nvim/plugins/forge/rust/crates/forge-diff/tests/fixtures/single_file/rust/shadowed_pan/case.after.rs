fn pan(offset: i16, preset: Option<i16>) -> i16 {
    let fallback = offset.clamp(-100, 100);
    preset.map(|offset| offset / 2).unwrap_or(fallback)
}
