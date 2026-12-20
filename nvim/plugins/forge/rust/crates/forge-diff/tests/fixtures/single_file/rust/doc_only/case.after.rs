fn offset(input: i16) -> u16 {
    (input as u16) ^ 0x8000
}

/// Scale a sample to the signed output range.
fn signed(input: u16) -> i16 {
    (input ^ 0x8000) as i16
}
