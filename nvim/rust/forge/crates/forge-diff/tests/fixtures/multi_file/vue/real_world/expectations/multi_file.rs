pub(super) fn check(project: &crate::Project) {
    project.moved("src/readings.ts", "src/useReview.ts", "function needsReview(row: Reading): boolean {");
}
