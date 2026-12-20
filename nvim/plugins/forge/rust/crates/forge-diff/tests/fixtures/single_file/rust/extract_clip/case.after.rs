fn encode(raw: i32) -> u8 {
    let clipped = unsigned(raw);
    (clipped as u8) & 0xfc
}

fn unsigned(raw: i32) -> i32 {
    let biased = raw.saturating_add(128);
    biased.clamp(0, 255)
}
