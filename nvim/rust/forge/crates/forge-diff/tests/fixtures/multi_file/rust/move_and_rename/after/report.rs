pub fn percent(value: u64, limit: u64) -> u64 {
    value * 100 / limit.max(1)
}

pub fn active_ticks(total: u64, paused: u64) -> u64 {
    total.saturating_sub(paused)
}
