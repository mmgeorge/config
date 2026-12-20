fn decode(sample: u16) -> i16 {
    (sample ^ 0x8000) as i16
}

fn encode(sample: i16) -> u16 {
    sample as u16 ^ 0x8000
}

fn monitor(raw: u16) -> u16 {
    let signed = decode(raw);
    encode(signed.saturating_mul(2))
}
