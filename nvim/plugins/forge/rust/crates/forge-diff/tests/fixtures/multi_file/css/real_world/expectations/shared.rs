pub(super) fn check(project: &crate::Project) {
    // Moving the arrival animation and extending its duration must leave the compass alone.
    project.delete("fieldbook-tokens.css", "@keyframes signal-arrival {");
    project.insert("fieldbook.css", "@keyframes signal-arrival {");
    project.replace(
        "fieldbook.css",
        "animation: signal-arrival 360ms",
        "animation: signal-arrival 420ms",
    );
    project.keep("fieldbook-tokens.css", "@keyframes dial-sweep {");
    project.keep("fieldbook.css", "animation: dial-sweep 2s linear infinite");
}
