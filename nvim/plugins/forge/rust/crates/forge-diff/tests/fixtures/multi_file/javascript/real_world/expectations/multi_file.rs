pub(super) fn check(project: &crate::Project) {
    project.moved("shipping/custody.js", "shipping/round.mjs", "function label(parts, ...values) {");
}
