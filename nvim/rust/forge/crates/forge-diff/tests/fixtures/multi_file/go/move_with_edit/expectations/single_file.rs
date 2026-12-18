pub(super) fn check(project: &crate::Project) {
    project.delete("station.go", "depth <= 120");
    project.insert("limits.go", "depth <= 150");
}
