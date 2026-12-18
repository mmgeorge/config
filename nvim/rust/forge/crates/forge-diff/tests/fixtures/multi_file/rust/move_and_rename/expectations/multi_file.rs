pub(super) fn check(project: &crate::Project) {
    project.renamed_move("clock.rs", "report.rs", "net_ticks", "active_ticks");
}
