pub(super) fn check(project: &crate::Project) {
    // Rising gains a palette branch only after the existing missing-sample guard.
    project.insert("observation.slang", "Rising = 4,");
    project.insert("observation.slang", "if (state == Condition.Normal && rise > 0.25)");
    project.insert("markers.slang", "case Condition.Rising: return lerp(normal, watch, 0.5);");
    project.replace(
        "markers.slang",
        "view.palette.lookup(reading.condition())",
        "view.palette.colorFor(reading.condition())",
    );
    project.keep("observation.slang", "if (samples == 0) return Condition.Missing;");
}
