pub(super) fn check(project: &crate::Project) {
    // Keep the manifest's path binding distinct from the route address.
    project.delete("deployment/dispatch.cue", "#Route: {");
    project.insert("deployment/schema.cue", "#Route: {");
    project.replace("deployment/dispatch.cue", "topic: path", "topic: address");
    project.replace(
        "deployment/maintenance.cue",
        r##"tickets: [=~"^pier-[0-9]+$"]: _#Inspection"##,
        r##"tickets: [=~"^pier-[0-9]+$"]: _#WorkOrder"##,
    );
    project.keep("deployment/dispatch.cue", "for path, _ in routes {path}");
}
