pub fn net_ticks(total: u64, paused: u64) -> u64 {
    total.saturating_sub(paused)
}

pub fn minutes(ticks: u64) -> u64 {
    ticks / 60
}
