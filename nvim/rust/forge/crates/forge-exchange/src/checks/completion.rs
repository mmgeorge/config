use super::{CheckRun, CheckState};
use forge_checks::results::{CaseStatus, Severity};
use forge_provider_api::forge::{
    CheckDiagnostic, CheckOutcome, CheckResult, CheckResultState, CheckSeverity, CheckTestCounts,
    CheckTestReport,
};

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
                let mut omitted_diagnostics = 0;
                let mut error = command.error.clone();
                match &command.result {
                    Some(forge_checks::adapter_result::AdapterResult::Diagnostics(result)) => {
                        error = error
                            .or_else(|| result.error.clone())
                            .or_else(|| result.protocol_error.clone());
                        omitted_diagnostics = result.truncated.values().sum();
                        diagnostics.extend(result.diagnostics.iter().map(|diagnostic| {
                            CheckDiagnostic {
                                severity: match diagnostic.severity {
                                    Severity::Error => CheckSeverity::Error,
                                    Severity::Warning => CheckSeverity::Warning,
                                    Severity::Info => CheckSeverity::Info,
                                    Severity::Hint => CheckSeverity::Hint,
                                },
                                message: diagnostic.message.clone(),
                                path: diagnostic.path.clone(),
                                line: diagnostic.range.map(|range| range.start().line()),
                                column: diagnostic.range.map(|range| range.start().column()),
                                code: diagnostic.code.clone(),
                                test_id: None,
                            }
                        }));
                    }
                    Some(forge_checks::adapter_result::AdapterResult::Tests(result)) => {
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
                        } else {
                            tests = Some(counts);
                        }
                    }
                    Some(forge_checks::adapter_result::AdapterResult::Format(result)) => {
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
                    omitted_diagnostics,
                    diagnostics,
                }
            })
            .collect(),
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
