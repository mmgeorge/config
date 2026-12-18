pub(super) fn check(project: &crate::Project) {
    // The review provider owns the predicate. Follow the action slot at both ends.
    project.delete("src/readings.ts", "export function needsReview(row: Reading)");
    project.insert("src/useReview.ts", "export function needsReview(row: Reading)");
    project.replace("src/ReadingTable.vue", "<slot name=\"action\"", "<slot name=\"reviewAction\"");
    project.replace("src/App.vue", "<template #action=", "<template #reviewAction=");
    project.keep("src/ReadingTable.vue", "caption?(): VNodeChild");
}
