pub(super) fn check(project: &crate::Project) {
    project.delete("network.bash", "parse_height() {");
    project.insert("observations.bash", "parse_height() {");
}
