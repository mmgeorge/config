pub(super) fn check(project: &crate::Project) {
    // Replay renames its own callback.
    // The archive has an independent callback with the same original name.
    project.replace("replay.c", "static bool collect(", "static bool collect_sample(");
    project.replace(
        "replay.c",
        "only_samples, collect, &samples",
        "only_samples, collect_sample, &samples",
    );
    project.insert("archive.c", "record_peaks(log, stats)");
    project.replace("receiver.c", "uint16_t value = magnitude(sample)", "int32_t widened = sample");
    project.keep("archive.c", "static bool collect(");
}
