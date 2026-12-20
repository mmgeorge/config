pub(super) fn check(project: &crate::Project) {
    // Each form identifier must change with its JavaScript selector.
    project.replace("handover.html", "<form id=\"worksheet\"", "<form id=\"shift-sheet\"");
    project.replace(
        "handover.js",
        "querySelector(\"#worksheet\")",
        "querySelector(\"#shift-sheet\")",
    );
    project.replace("handover.html", "id=\"words\"", "id=\"note-count\"");
    project.replace("handover.js", "querySelector(\"#words\")", "querySelector(\"#note-count\")");
    project.keep("handover.js", "document.querySelector(\"#preview\").disabled = false");
}
