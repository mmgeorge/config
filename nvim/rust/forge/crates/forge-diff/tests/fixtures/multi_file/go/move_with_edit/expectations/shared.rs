pub(super) fn check(project: &crate::Project) {
    project.keep("station.go", "return inRange(depth)");
    project.keep("limits.go", "const floor = 0");
}
