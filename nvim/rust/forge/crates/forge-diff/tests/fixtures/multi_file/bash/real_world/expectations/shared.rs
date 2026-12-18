pub(super) fn check(project: &crate::Project) {
    // The signed parser leaves the roster. Equal peaks now update the timestamp.
    project.delete("network.bash", "parse_height() {");
    project.insert("observations.bash", "parse_height() {");
    project.replace("observations.bash", "value > highest[$code]", "value >= highest[$code]");
    project.replace("observations.bash", "Peak %s", "Latest peak %s");
    project.keep("shift.bash", "Usage: bash shift.bash [-e] [-s CODE]");
}
