pub(super) fn check(project: &crate::Project) {
    project.delete("submit.rs", "samples.dedup();");
    project.insert("batch.rs", "samples.dedup();");
}
