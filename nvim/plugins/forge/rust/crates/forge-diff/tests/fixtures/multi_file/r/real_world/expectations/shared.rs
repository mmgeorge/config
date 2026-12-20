pub(super) fn check(project: &crate::Project) {
    // The lifted model receives its curve explicitly. Scheduled coverage keeps its denominator.
    project.replace("R/trend.R", "fit_one <- function(grid)", "fit_station <- function(grid, curve)");
    project.replace("R/trend.R", "lapply(object$grids, fit_one)", "lapply(object$grids, fit_station, curve = curve)");
    project.insert("R/review.R", r#"critical = sum(grid$alarm == "critical")"#);
    project.keep("R/review.R", "coverage = mean(available[grid$scheduled])");
    project.insert("report.R", "report_means(review)");
}
