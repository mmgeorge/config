pub(super) fn check(project: &crate::Project) {
    project.replace("labels.ts", r#"from "./heats""#, r#"from "./timing""#);
    project.keep("labels.ts", "formatLap(ms)");
    project.keep("heats.ts", "lapsPerHeat = 4");
}
