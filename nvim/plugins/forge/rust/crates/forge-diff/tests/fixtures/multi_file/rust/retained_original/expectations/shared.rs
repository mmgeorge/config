pub(super) fn check(project: &crate::Project) {
    // The reader still owns its validator even though the writer gains a copy.
    project.keep("reader.rs", "pub fn admissible(");
    project.insert("writer.rs", "pub fn admissible(");
    project.replace("reader.rs", "count * 4", "count * 8");
}
