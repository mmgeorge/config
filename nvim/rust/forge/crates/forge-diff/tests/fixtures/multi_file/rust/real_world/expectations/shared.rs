pub(super) fn check(project: &crate::Project) {
    // Only a completed dispatch gets the new terminal method.
    // The bulletin still builds normally.
    project.replace(
        "examples/bulletin/delivery.rs",
        "pub fn build(self) -> Dispatch",
        "pub fn seal(self) -> Dispatch",
    );
    project.replace("examples/bulletin/main.rs", ".priority(2)", ".priority(3)");
    project.replace(
        "src/network.rs",
        "matched.then_some(stop.station)",
        "stop.matches(name).then_some(stop.station)",
    );
    project.keep("examples/bulletin/main.rs", ".build()?");
    project.keep("src/network.rs", "BAY => (\"Baie d’Été\"");
}
