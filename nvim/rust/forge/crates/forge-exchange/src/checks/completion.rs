use super::{CheckRun, CheckState};
use forge_checks::adapter_result::AdapterResult;
use forge_checks::results::{CaseStatus, Diagnostic, Severity};
use forge_provider_api::forge::{
    CheckDiagnostic, CheckOutcome, CheckResult, CheckResultState, CheckSeverity, CheckTestCounts,
    CheckTestReport,
};
use std::collections::{BTreeMap, HashSet};

/// Identify a selected command whose collected failure can be reported before the run ends.
pub fn has_reportable_failure<Context>(command: &super::CommandCheck<Context>) -> bool {
    command.selected
        && command.completed_at_ms.is_some()
        && matches!(
            command.state,
            CheckState::Failed
                | CheckState::Blocked
                | CheckState::ConfigurationError
                | CheckState::ExecutionError
                | CheckState::Stale
        )
}

/// Address the complete result message associated with the run.
pub fn result_message_id(run_id: &str) -> String {
    format!("check-result:{run_id}")
}

/// Project collected evidence without claiming it validates a later workspace snapshot.
pub fn result(run: &CheckRun, exchange_id: &str) -> CheckResult {
    CheckResult {
        run_id: run.id.clone(),
        exchange_id: exchange_id.into(),
        state: state(run.state),
        complete: run.completed_at_ms.is_some(),
        checks: run
            .commands
            .iter()
            .filter(|command| command.selected)
            .map(|command| {
                let mut diagnostics = Vec::new();
                let mut tests = None;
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
                    let truncated = report.truncated_diagnostics();
                    omitted_diagnostics = truncated.values().sum();
                    counts.insert(CheckSeverity::Error, 0);
                    counts.insert(CheckSeverity::Warning, 0);
                    for (&level, &count) in truncated {
                        counts.insert(severity(level), count);
                    }
                    let findings = report.diagnostics();
                    for finding in findings {
                        *counts.entry(severity(finding.severity)).or_default() += 1;
                    }
                    let level = if findings.iter().any(|item| item.severity == Severity::Error) {
                        Severity::Error
                    } else {
                        Severity::Warning
                    };
                    if has_reportable_failure(command) {
                        let mut seen = HashSet::new();
                        for finding in findings.iter().filter(|item| item.severity == level) {
                            let item = project(finding);
                            let bytes = summary_bytes(&item);
                            if bytes <= remaining && seen.insert(item.clone()) {
                                remaining -= bytes;
                                diagnostics.push(item);
                            }
                        }
                    }
                    summary_omitted = findings.len() - diagnostics.len();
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
                        let mut counts = CheckTestCounts {
                            total: result.cases.len(),
                            passed: 0,
                            failed: 0,
                            skipped: 0,
                            unfinished: 0,
                        };
                        let mut failed_cases = Vec::new();
                        for case in &result.cases {
                            match case.status {
                                Some(CaseStatus::Passed) => counts.passed += 1,
                                Some(CaseStatus::Skipped) => counts.skipped += 1,
                                Some(
                                    CaseStatus::Failed | CaseStatus::TimedOut | CaseStatus::Errored,
                                ) => {
                                    counts.failed += 1;
                                    failed_cases.push(case.id.as_str().to_owned());
                                }
                                None => counts.unfinished += 1,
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
                        if run
                            .context
                            .as_ref()
                            .is_some_and(|context| context.snapshot.explicit.is_some())
                        {
                            if counts.total != counts.unfinished {
                                test_report = Some(CheckTestReport {
                                    complete: counts.unfinished == 0
                                        && result.not_found.is_empty()
                                        && !result.cancelled
                                        && result.protocol_error.is_none(),
                                    passed: counts.passed,
                                    failed: counts.failed,
                                    skipped: counts.skipped,
                                    failed_cases,
                                });
                            }
                        } else if counts.total != counts.unfinished || result.diagnostics.is_empty()
                        {
                            tests = Some(counts);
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
                                                | forge_checks::results::FormatStatus::Failed
                                        )
                                    )
                                })
                                .map(|file| CheckDiagnostic {
                                    severity: CheckSeverity::Error,
                                    message: file.message.clone().unwrap_or_else(|| {
                                        "File was not successfully formatted".into()
                                    }),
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
                CheckOutcome {
                    invocation: command.context.as_ref().and_then(|context| {
                        match &context.selection {
                            super::CheckSelection::Explicit { invocation } => {
                                Some(invocation.clone())
                            }
                            _ => None,
                        }
                    }),
                    outcome: command
                        .context
                        .as_ref()
                        .and_then(|context| context.outcome.clone()),
                    id: command.context.as_ref().map_or_else(
                        || command.id.clone(),
                        |context| context.definition_id.clone(),
                    ),
                    label: command
                        .context
                        .as_ref()
                        .map_or_else(|| command.command.clone(), |context| context.label()),
                    state: state(command.state),
                    source_identity: command
                        .evidence
                        .as_ref()
                        .map(|evidence| evidence.source_identity.clone()),
                    reused: command.reused_from.is_some(),
                    exit_code: command.exit_code,
                    error,
                    tests,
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

/// Project one actionable source location and its first located explanation.
fn project(finding: &Diagnostic) -> CheckDiagnostic {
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
        CheckState::Interrupted | CheckState::Stopped => CheckResultState::Cancelled,
        CheckState::Skipped => CheckResultState::Skipped,
        CheckState::Pending
        | CheckState::Running
        | CheckState::Blocked
        | CheckState::ConfigurationError
        | CheckState::ExecutionError
        | CheckState::Stale => CheckResultState::Blocked,
    }
}
