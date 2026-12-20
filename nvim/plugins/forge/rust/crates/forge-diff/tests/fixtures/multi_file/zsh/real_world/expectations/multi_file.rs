pub(super) fn check(project: &crate::Project) {
    let (old, new) = project.transfer("soundings.zsh", "briefing.zsh", "trend() {");
    assert!(old.contains("steady"));
    assert!(new.contains("unchanged") && new.contains("delta >= 0.005"));
}
