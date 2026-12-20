pub(super) fn check(project: &crate::Project) {
    project.extraction(
        "submit.rs", "batch.rs",
        "samples.sort_unstable();\n    samples.dedup();",
        "normalize(samples);",
        "pub fn normalize(samples: &mut Vec<i32>) {\n    samples.sort_unstable();\n    samples.dedup();\n}",
    );
}
