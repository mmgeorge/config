pub(super) fn check(project: &crate::Project) {
    project.keep("submit.rs", "publish(samples);");
    project.keep("batch.rs", "pub fn publish(");
    project.insert("submit.rs", "normalize(samples);");
}
