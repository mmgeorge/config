pub(super) fn check(project: &crate::Project) {
    // History uses the renamed display command. The minimum joins the existing maximum.
    project.replace("stations.nu", "export def label [reading:", "export def describe [reading:");
    project.replace("watch.nu", "(display label $row)", "(display describe $row)");
    project.insert("watch.nu", "let longest = (longest-gap $moments)");
    project.insert("stations.nu", "minimum: (if ($samples > 0)");
    project.keep("stations.nu", "maximum: (if ($heights | is-not-empty)");
}
