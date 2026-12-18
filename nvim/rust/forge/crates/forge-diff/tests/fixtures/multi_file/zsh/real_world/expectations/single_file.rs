pub(super) fn check(project: &crate::Project) {
    project.delete("soundings.zsh", "trend() {");
    project.insert("briefing.zsh", "trend() {");
}
