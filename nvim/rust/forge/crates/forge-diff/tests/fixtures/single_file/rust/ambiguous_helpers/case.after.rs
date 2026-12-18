fn quote(cents: u32) -> u32 {
    cents + 20
}

fn round_cash(cents: u32) -> u32 {
    cents.div_ceil(5) * 5
}

fn round_credit(cents: u32) -> u32 {
    cents.div_ceil(5) * 5
}
