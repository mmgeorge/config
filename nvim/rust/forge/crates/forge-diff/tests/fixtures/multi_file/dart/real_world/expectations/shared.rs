pub(super) fn check(project: &crate::Project) {
    // The stall comparator and its caller change together.
    // Rejecting empty product codes preserves error handling.
    project.replace(
        "lib/src/catalogue.dart",
        "int compareSlot(StallId other)",
        "int comparePosition(StallId other)",
    );
    project.replace("bin/saturday.dart", "a.compareSlot(b)", "a.comparePosition(b)");
    project.replace(
        "lib/src/intake.dart",
        "when count > 0:",
        "when count > 0 && code.trim().isNotEmpty:",
    );
    project.keep("lib/src/intake.dart", "on ArgumentError catch (error)");
}
