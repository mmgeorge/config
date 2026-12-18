pub(super) fn check(project: &crate::Project) {
    // The report classifies pickups and orders them with the newly supplied policy.
    project.insert("src/dispatch-risk.ts", "export class DispatchRiskPolicy {");
    project.insert("src/dispatch-risk.ts", "if (remaining <= 0) return \"missed\"");
    project.insert("src/operations-report.ts", "const risk = DispatchRiskPolicy.assess({");
    project.insert(
        "src/operations-report.ts",
        "DispatchRiskPolicy.rank(left.risk) - DispatchRiskPolicy.rank(right.risk)",
    );
    project.keep("src/operations-report.ts", "private manifest(window: ReportWindow, now: number");
}
