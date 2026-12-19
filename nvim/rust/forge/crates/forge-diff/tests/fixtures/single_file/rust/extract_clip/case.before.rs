fn encode(raw: i32) -> u8 {
    let biased = raw.saturating_add(128);
    let clipped = biased.clamp(0, 255);
    (clipped as u8) & 0xf0
}
