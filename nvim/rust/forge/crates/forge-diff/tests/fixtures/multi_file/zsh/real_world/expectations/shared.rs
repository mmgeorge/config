pub(super) fn check(project: &crate::Project) {
    // The trend calculation changes thresholds in its new home. Outages still reset adjacency.
    project.delete("soundings.zsh", "trend() {");
    project.insert("briefing.zsh", "trend() {");
    project.insert("briefing.zsh", "delta >= 0.005");
    project.insert("briefing.zsh", "delta <= -0.005");
    project.keep("soundings.zsh", r#"unset "previous[$code]" "latest[$code]""#);
}
