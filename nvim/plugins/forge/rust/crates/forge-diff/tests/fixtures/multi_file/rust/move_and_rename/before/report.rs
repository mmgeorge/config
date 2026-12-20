pub fn percent(value: u64, limit: u64) -> u64 {
    value * 100 / limit.max(1)
}
