use super::{CheckRun, CheckState};
use forge_checks::adapter_result::AdapterResult;
use forge_checks::results::{CaseStatus, Diagnostic, Severity};
use forge_provider_api::forge::{
    CheckDiagnostic, CheckOutcome, CheckResult, CheckResultState, CheckSeverity, CheckTestReport,
};
use std::collections::{BTreeMap, HashSet};

/// Address the result message associated with the run.
pub fn result_message_id(run_id: &str) -> String {
    format!("check-result:{run_id}")
}

/// Summarize evidence collected by the check run.
pub fn result(run: &CheckRun, exchange_id: &str) -> CheckResult {
    CheckResult {
        run_id: run.id.clone(),
        exchange_id: exchange_id.into(),
        state: state(run.state),
        checks: run
            .commands
            .iter()
            .map(|command| {
                let mut diagnostics = Vec::new();
                let mut test_report = None;
                let mut artifacts = Vec::new();
                let mut omitted_artifacts = 0;
                // Match the free-form evidence budget of a check_detail page.
                let mut remaining = 64 * 1024;
                let mut counts = BTreeMap::new();
                let mut summary_omitted = 0;
                let mut omitted_diagnostics = 0;
                let mut error = command.error.clone();
                if let Some(report) = &command.result {
                    counts.insert(CheckSeverity::Error, 0);
                    counts.insert(CheckSeverity::Warning, 0);
                    for (level, count) in report.truncated_diagnostics() {
                        omitted_diagnostics += count;
                        counts.insert(severity(level), count);
                    }
                    let findings = report.diagnostics();
                    for finding in findings {
                        *counts.entry(severity(finding.severity)).or_default() += 1;
                    }
                }
                match &command.result {
                    Some(AdapterResult::Diagnostics(result)) => {
                        error = error
                            .or_else(|| result.error.clone())
                            .or_else(|| result.protocol_error.clone());
                        if command.state == CheckState::Passed {
                            let mut seen = HashSet::new();
                            for (path, _) in &result.artifacts {
                                if seen.insert(path) {
                                    if path.len() <= remaining {
                                        remaining -= path.len();
                                        artifacts.push(path.clone());
                                    } else {
                                        omitted_artifacts += 1;
                                    }
                                }
                            }
                        }
                    }
                    Some(AdapterResult::Tests(result)) => {
                        error = error
                            .or_else(|| result.error.clone())
                            .or_else(|| result.protocol_error.clone());
                        let (mut passed, mut skipped, mut unfinished) = (0, 0, 0);
                        let mut failed_cases = Vec::new();
                        for case in &result.cases {
                            match case.status {
                                Some(CaseStatus::Passed) => passed += 1,
                                Some(CaseStatus::Skipped) => skipped += 1,
                                Some(
                                    CaseStatus::Failed | CaseStatus::TimedOut | CaseStatus::Errored,
                                ) => failed_cases.push(case.id.as_str().to_owned()),
                                None => unfinished += 1,
                            }
                            diagnostics.extend(case.failures.iter().map(|failure| {
                                CheckDiagnostic {
                                    severity: CheckSeverity::Error,
                                    message: failure.message.clone(),
                                    path: failure.path.clone(),
                                    line: failure.line,
                                    column: None,
                                    code: None,
                                    test_id: Some(case.id.as_str().to_owned()),
                                    related: None,
                                }
                            }));
                        }
                        if unfinished != result.cases.len() {
                            test_report = Some(CheckTestReport {
                                complete: unfinished == 0
                                    && result.not_found.is_empty()
                                    && !result.cancelled
                                    && result.protocol_error.is_none(),
                                passed,
                                failed: failed_cases.len(),
                                skipped,
                                failed_cases,
                            });
                        }
                    }
                    Some(AdapterResult::Format(result)) => {
                        error = error
                            .or_else(|| result.error.clone())
                            .or_else(|| result.protocol_error.clone());
                        diagnostics.extend(
                            result
                                .files
                                .iter()
                                .filter(|file| {
                                    matches!(
                                        file.status,
                                        None | Some(
                                            forge_checks::results::FormatStatus::Unformatted
                                        )
                                    )
                                })
                                .map(|file| CheckDiagnostic {
                                    severity: CheckSeverity::Error,
                                    message: "File was not successfully formatted".into(),
                                    path: Some(file.path.clone()),
                                    line: None,
                                    column: None,
                                    code: None,
                                    test_id: None,
                                    related: None,
                                }),
                        );
                    }
                    None => {}
                }
                if let Some(report) = &command.result {
                    let findings = report.diagnostics();
                    let mut seen = HashSet::new();
                    for level in [Severity::Error, Severity::Warning] {
                        for finding in findings.iter().filter(|item| item.severity == level) {
                            let item = diagnostic(finding);
                            let bytes = summary_bytes(&item);
                            if bytes <= remaining && seen.insert(item.clone()) {
                                remaining -= bytes;
                                diagnostics.push(item);
                            }
                        }
                    }
                    summary_omitted = findings.len() - seen.len();
                }
                CheckOutcome {
                    invocation: Some(command.context.selection.clone()),
                    outcome: command.context.outcome.clone(),
                    id: command.context.definition_id.clone(),
                    label: command.context.label(),
                    state: state(command.state),
                    exit_code: command.exit_code,
                    error,
                    test_report,
                    duration_ms: command
                        .completed_at_ms
                        .and_then(|end| command.elapsed_ms(end)),
                    counts,
                    summary_omitted,
                    artifacts,
                    omitted_artifacts,
                    omitted_diagnostics,
                    diagnostics,
                }
            })
            .collect(),
    }
}

/// Summarize one actionable source location and its first located explanation.
fn diagnostic(finding: &Diagnostic) -> CheckDiagnostic {
    let mut item = CheckDiagnostic {
        severity: severity(finding.severity),
        message: finding.message.clone(),
        path: finding.path.clone(),
        line: finding.range.map(|range| range.start().line()),
        column: finding.range.map(|range| range.start().column()),
        code: finding.code.clone(),
        test_id: None,
        related: None,
    };
    if let Some((path, start, message)) = finding.related.iter().find_map(|related| {
        Some((
            related.path.as_ref()?,
            related.range?.start(),
            &related.message,
        ))
    }) {
        item.set_related(path.clone(), start.line(), start.column(), message.clone());
    }
    item
}

/// Charge free-form fields once for each distinct finding included in the summary.
fn summary_bytes(item: &CheckDiagnostic) -> usize {
    item.message.len()
        + item.path.as_ref().map_or(0, String::len)
        + item.code.as_ref().map_or(0, String::len)
        + item
            .related
            .as_ref()
            .map_or(0, |related| related.path.len() + related.message.len())
}

/// Map adapter severity into the provider protocol.
fn severity(level: Severity) -> CheckSeverity {
    match level {
        Severity::Error => CheckSeverity::Error,
        Severity::Warning => CheckSeverity::Warning,
        Severity::Info => CheckSeverity::Info,
        Severity::Hint => CheckSeverity::Hint,
    }
}

/// Map execution states to terminal result vocabulary.
fn state(state: CheckState) -> CheckResultState {
    match state {
        CheckState::Passed => CheckResultState::Passed,
        CheckState::Failed => CheckResultState::Failed,
        CheckState::Interrupted => CheckResultState::Cancelled,
        CheckState::Skipped => CheckResultState::Skipped,
        CheckState::Pending
        | CheckState::Running
        | CheckState::Blocked
        | CheckState::ConfigurationError
        | CheckState::ExecutionError => CheckResultState::Blocked,
    }
}
