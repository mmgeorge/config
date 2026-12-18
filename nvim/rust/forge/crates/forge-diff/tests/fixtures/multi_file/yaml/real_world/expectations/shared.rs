pub(super) fn check(project: &crate::Project) {
    // The new report count and longer review window leave the second shift's repeat unset.
    project.replace("network.yaml", "contact: &desk", "contact: &nightDesk");
    project.insert("network.yaml", "Missing heights: {{ gaps }}");
    project.replace(
        "rotations.yaml",
        "gap longer than ten minutes.",
        "gap longer than fifteen minutes.",
    );
    project.insert("rotations.yaml", "action: verify");
    project.keep("rotations.yaml", "repeat: null");
}
