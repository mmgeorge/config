pub(super) fn check(project: &crate::Project) {
    // The span overload changes at the export, definition and call.
    // Each reading still uses the scalar overload.
    project.replace(
        "modules/tide.cppm",
        "void observe(std::span<const Reading> batch)",
        "void observe_batch(std::span<const Reading> batch)",
    );
    project.replace(
        "modules/tide.cpp",
        "Station::observe(std::span<const Reading> batch)",
        "Station::observe_batch(std::span<const Reading> batch)",
    );
    project.replace(
        "modules/report.cpp",
        "bay.observe(observations)",
        "bay.observe_batch(observations)",
    );
    project.keep("modules/tide.cpp", "for (const auto& reading : batch) observe(reading)");
}
