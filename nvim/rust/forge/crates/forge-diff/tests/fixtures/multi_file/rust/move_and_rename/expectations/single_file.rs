pub(super) fn check(project: &crate::Project) {
    project.delete("clock.rs", "fn net_ticks(");
    project.insert("report.rs", "fn active_ticks(");
}
