pub(super) fn check(project: &crate::Project) {
    // The major interval changes while both calls adopt the helper name. Confidence filtering remains independent.
    project.replace(
        "contours.wgsl",
        "let minor = coverage(depth, settings.interval);",
        "let minor = line_coverage(depth, settings.interval);",
    );
    project.replace(
        "contours.wgsl",
        "coverage(depth, settings.interval * 5.0)",
        "line_coverage(depth, settings.interval * 4.0)",
    );
    project.replace(
        "reduce.wgsl",
        "minimum_confidence: f32 = 0.6;",
        "minimum_confidence: f32 = 0.65;",
    );
    project.insert("reduce.wgsl", "atomicAdd(&results.accepted, summary.count);");
    project.keep("quality.wgsl", "return legend.estimated;");
}
