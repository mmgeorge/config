pub(super) fn check(project: &crate::Project) {
    project.delete("heats.ts", "function formatLap(");
    project.insert("timing.ts", "function formatLap(");
}
