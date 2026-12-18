pub(super) fn check(project: &crate::Project) {
    // Follow the worksheet definitions into the manual and distinguish the two operator notes.
    project.delete("quality.md", "<dd>The instrument supplied the reported height.</dd>");
    project.insert("field-manual.md", "<dd>The instrument supplied the reported height.</dd>");
    project.replace(
        "quality.md",
        "> Retain the estimate in the chart.",
        "> Label the estimate in the chart.",
    );
    project.replace(
        "shift-report.md",
        "[plot]: ../../html/integration/levels.svg",
        "[tide-chart]: ../../html/integration/levels.svg",
    );
    project.keep("quality.md", "No height available. Receiver log requested.");
}
