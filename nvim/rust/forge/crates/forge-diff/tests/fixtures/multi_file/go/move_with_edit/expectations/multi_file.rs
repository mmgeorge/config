pub(super) fn check(project: &crate::Project) {
    let (before, after) = project.transfer("station.go", "limits.go", "func inRange(depth int) bool");
    assert_eq!(before.replace("120", "150"), after);
}
