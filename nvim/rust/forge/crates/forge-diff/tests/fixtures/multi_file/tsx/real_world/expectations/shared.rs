pub(super) fn check(project: &crate::Project) {
    // The provider takes over indexing while the renamed dashboard remains the root component.
    project.delete("src/observations.ts", "export function observationsIndex(");
    project.insert("src/SurveyContext.tsx", "function observationsIndex(");
    project.replace(
        "src/Dashboard.tsx",
        "export function Dashboard(",
        "export function SurveyDashboard(",
    );
    project.replace("src/main.tsx", "<Dashboard date=", "<SurveyDashboard date=");
    project.keep("src/observations.ts", "export function timeFormat(time: number)");
}
