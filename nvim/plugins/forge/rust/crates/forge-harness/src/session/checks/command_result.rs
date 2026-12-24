use super::adapter::{AdapterError, AdapterResult, RunExit};
use super::explicit::execute::{ExecutionResult, Outcome};
use super::model::CheckCommand;
use super::{CheckState, CommandCheck};
use forge_protocol::checks::ProcessOutcome;

/// Record the process exit and adapter report on the completed command.
pub(super) fn record(
    check: &mut CommandCheck<CheckCommand>,
    mut command: CheckCommand,
    result: ExecutionResult,
    inactivity_timeout: bool,
) {
    let ExecutionResult { outcome, report } = result;
    command.outcome = process_outcome(&outcome, inactivity_timeout);
    match outcome {
        Outcome::Exited(exit) => record_exit(check, exit, report.as_ref()),
        Outcome::LaunchFailed(error) => {
            check.state = CheckState::Blocked;
            check.error = Some(error);
        }
        Outcome::Terminated => {
            check.state = CheckState::Failed;
            check.error = Some("check process terminated without an exit code".into());
        }
        Outcome::TimedOut => {
            check.state = CheckState::Failed;
            check.error = Some(AdapterError::Timeout.to_string());
        }
        Outcome::Cancelled if inactivity_timeout => {
            check.state = CheckState::Failed;
            check.error = Some(AdapterError::InactivityTimeout.to_string());
        }
        Outcome::Cancelled => check.state = CheckState::Interrupted,
        Outcome::RunnerFailed(error) => {
            if let AdapterError::Command { code, .. } = &error {
                check.exit_code = *code;
            }
            let error = crate::HarnessError::from(error);
            check.state = CheckState::Failed;
            check.error = Some(format!("{error:#}"));
        }
    }
    if check.state == CheckState::Passed {
        command.resolved = Some(command.selection.clone());
    }
    check.context = command;
    check.result = report;
}

fn process_outcome(outcome: &Outcome, inactivity_timeout: bool) -> Option<ProcessOutcome> {
    match outcome {
        Outcome::Exited(exit) => exit.code.map(|code| ProcessOutcome::Exited { code }),
        Outcome::Terminated => Some(ProcessOutcome::Terminated),
        Outcome::LaunchFailed(message) => Some(ProcessOutcome::LaunchFailed {
            message: message.clone(),
        }),
        Outcome::TimedOut => Some(ProcessOutcome::TimedOut),
        Outcome::Cancelled if inactivity_timeout => Some(ProcessOutcome::TimedOut),
        Outcome::Cancelled => Some(ProcessOutcome::Cancelled),
        Outcome::RunnerFailed(AdapterError::Command { code, .. }) => {
            code.map(|code| ProcessOutcome::Exited { code })
        }
        Outcome::RunnerFailed(_) => None,
    }
}

fn record_exit(
    check: &mut CommandCheck<CheckCommand>,
    exit: RunExit,
    report: Option<&AdapterResult>,
) {
    check.exit_code = exit.code;
    let Some(report) = report else {
        check.state = if exit.success {
            CheckState::Passed
        } else {
            CheckState::Failed
        };
        return;
    };
    let (state, error) = match report {
        AdapterResult::Diagnostics(report) => (
            report.state(),
            report.protocol_error.clone().or_else(|| report.error.clone()),
        ),
        AdapterResult::Format(report) => (
            report.state(),
            report.protocol_error.clone().or_else(|| report.error.clone()),
        ),
        AdapterResult::Tests(report) => (
            report.state(),
            report
                .error
                .clone()
                .or_else(|| report.protocol_error.clone())
                .or_else(|| {
                    (!report.not_found.is_empty())
                        .then(|| "requested test item was not found".into())
                })
                .or_else(|| {
                    report
                        .cases
                        .is_empty()
                        .then(|| "the selection matched no tests".into())
                }),
        ),
    };
    check.state = state;
    check.error = error;
}
