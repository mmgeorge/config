pub(super) fn check(project: &crate::Project) {
    project.delete("src/readings.ts", "export function needsReview(row: Reading): boolean {");
    project.insert("src/useReview.ts", "export function needsReview(row: Reading): boolean {");
}
