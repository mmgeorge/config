pub(super) fn check(project: &crate::Project) {
    // Only the later BAY offset changes. The shift log gains a column independently of the public wording.
    project.replace("network.toml", "offset = +0.02", "offset = +0.015");
    project.replace(
        "briefing.toml",
        "Print only confirmed peaks.",
        "Print only confirmed peaks in metres.",
    );
    project.insert("briefing.toml", r##"{ name = "observed_at", width = 20 }"##);
    // The raw diff may move either station. Verify the earlier reading
    // under its station and date independently of that alignment.
    project.preserve_block("network.toml", "code = \"BAY\"", "[[stations]]",
        "[[stations.calibration]]\ndate = 2026-02-11\noffset = -0.04");
    project.keep("network.toml", "maintenance = \"Inspect cable at low tide\"");
}
