pub(super) fn check(project: &crate::Project) {
    // The briefing exposes the daily estimate count without widening the measured peak.
    project.insert("reports.sql", "count(*) FILTER (WHERE quality = 'estimated') AS estimates");
    project.replace("briefing.sql", "samples, outages, elevated", "samples, estimates, outages, elevated");
    project.keep("reports.sql", "max(height) FILTER (WHERE quality = 'measured') AS peak_measured");
    project.replace("intake.sql", "WHERE EXCLUDED.quality <= prior.quality", "WHERE tide.accepts_revision(");
    project.insert("intake.sql", "(old_height, old_quality) IS DISTINCT FROM (new_height, new_quality)");
}
