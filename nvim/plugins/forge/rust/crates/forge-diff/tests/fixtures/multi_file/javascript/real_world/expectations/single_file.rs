pub(super) fn check(project: &crate::Project) {
    project.delete("shipping/custody.js", "export function label(parts, ...values) {");
    project.insert("shipping/round.mjs", "export function label(parts, ...values) {");
}
