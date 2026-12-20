pub(super) fn check(project: &crate::Project) {
    // The shipping round now owns the tag. The outbound queue still has its own lookup.
    project.delete("shipping/custody.js", "export function label(parts, ...values)");
    project.insert("shipping/round.mjs", "export function label(parts, ...values)");
    project.replace(
        "shipping/round.mjs",
        "custody.label`Damaged label",
        "exceptions.push(label`Damaged label",
    );
    project.replace("shipping/custody.js", "if (find(crate.code))", "if (receiptGet(crate.code))");
    project.keep("shipping/custody.js", "if (!crate.sealed || find(crate.code))");
}
