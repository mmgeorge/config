mod clock;
mod report;

pub fn utilization(total: u64, paused: u64) -> u64 {
    report::percent(report::active_ticks(total, paused), total)
}
