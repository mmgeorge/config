pub(super) fn check(project: &crate::Project) {
    project.replace("lib.rs", "clock::net_ticks(total, paused)", "report::active_ticks(total, paused)");
    project.keep("clock.rs", "ticks / 60");
    project.keep("report.rs", "value * 100 / limit.max(1)");
}
