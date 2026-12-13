use std::sync::Arc;

use super::{Definition, Invocation, ScopeBinding, Selector};
use crate::checks::{
    adapter::{
        AdapterContext, AdapterError, AdapterProcesses, ProcessSpec, RunExit, RustNextestAdapter,
        VitestAdapter,
        events::{TestEventSink, TestProgress, TestRunResult},
    },
    invocation::CheckInvocation,
};

/// Execute configured commands and setup steps within the supervisor's process lifetime.
#[async_trait::async_trait]
pub trait CheckCommandExecutor: Send + Sync {
    /// Collect the command exit or report the reason execution stopped.
    async fn execute(
        &self,
        processes: &AdapterProcesses,
        command: ProcessSpec<'_>,
    ) -> Result<RunExit, AdapterError>;
}

/// Run configured commands through the host's process owner.
pub struct LocalCheckCommands;

#[async_trait::async_trait]
impl CheckCommandExecutor for LocalCheckCommands {
    async fn execute(
        &self,
        processes: &AdapterProcesses,
        command: ProcessSpec<'_>,
    ) -> Result<RunExit, AdapterError> {
        processes.spawn(command).await?.wait().await
    }
}

/// Publish optional execution observations without changing the execution outcome.
pub(in crate::checks) trait ProgressSink: Send + Sync {
    fn publish(&self, update: Arc<TestProgress>);
}

impl ProgressSink for tokio::sync::watch::Sender<Option<Arc<TestProgress>>> {
    fn publish(&self, update: Arc<TestProgress>) {
        self.send_replace(Some(update));
    }
}

/// Bind check execution to Forge-owned processes and progress delivery.
pub(in crate::checks) struct ExecutionContext<'a> {
    pub executor: &'a dyn CheckCommandExecutor,
    pub adapter: AdapterContext<'a>,
    pub progress: &'a dyn ProgressSink,
    pub setup: &'a tokio::sync::watch::Sender<Option<String>>,
}

/// Retain the process result independently of observed test results.
pub(in crate::checks) struct ExecutionResult {
    pub outcome: Outcome,
    pub test_report: Option<TestRunResult>,
}

/// Distinguish process failures from a command that exits unsuccessfully.
pub(in crate::checks) enum Outcome {
    Exited(RunExit),
    Terminated,
    LaunchFailed(String),
    TimedOut,
    Cancelled,
    RunnerFailed(AdapterError),
}

/// Execute one already validated operation under the check's owner.
#[async_trait::async_trait]
pub(in crate::checks) trait CheckAdapter: Send + Sync {
    /// Get the validated configuration used for capability inspection.
    fn definition(&self) -> &Definition;

    /// Execute one admitted invocation and retain its process outcome.
    async fn execute(
        &self,
        context: &ExecutionContext<'_>,
        request: &Invocation,
    ) -> Result<ExecutionResult, AdapterError>;
}

/// Collect setup commands in order before starting the selected backend.
pub(in crate::checks) async fn execute_with_before(
    backend: &dyn CheckAdapter,
    context: &ExecutionContext<'_>,
    request: &Invocation,
) -> Result<ExecutionResult, AdapterError> {
    let processes = context.adapter.processes;
    for (index, (argv, directory)) in backend.definition().before().enumerate() {
        let (program, args) = argv.split_first().expect("validated setup argv");
        let label = format!(
            "before step {}: {}",
            index + 1,
            crate::checks::invocation::display(program, args)
        );
        let directory = super::confined(context.adapter.workspace, directory, false)
            .map_err(|error| AdapterError::Selection(format!("{label}: {error:#}")))?;
        processes.log_append(&format!("{label}\n"));
        context.setup.send_replace(Some(label.clone()));
        let result = context
            .executor
            .execute(
                processes,
                ProcessSpec {
                    program,
                    args,
                    directory: &directory,
                    env: &[],
                    stdin: None,
                    log_stdout: true,
                },
            )
            .await;
        if matches!(&result, Ok(exit) if exit.success) {
            continue;
        }
        let outcome = match outcome(result)? {
            Outcome::Exited(exit) => Outcome::RunnerFailed(AdapterError::Command {
                command: label,
                code: exit.code,
                stderr: "Setup failed. See the check log for command output.".into(),
            }),
            other => other,
        };
        return Ok(ExecutionResult {
            outcome,
            test_report: None,
        });
    }
    if backend.definition().before().len() != 0 {
        context.setup.send_replace(None);
    }
    backend.execute(context, request).await
}

/// Run configured argv with closed stdin and capture its logs without a wire protocol.
pub(in crate::checks) struct CommandAdapter<'a>(pub &'a Definition, pub &'a CheckInvocation);

#[async_trait::async_trait]
impl CheckAdapter for CommandAdapter<'_> {
    fn definition(&self) -> &Definition {
        self.0
    }

    async fn execute(
        &self,
        context: &ExecutionContext<'_>,
        _request: &Invocation,
    ) -> Result<ExecutionResult, AdapterError> {
        let result = context
            .executor
            .execute(
                context.adapter.processes,
                ProcessSpec {
                    program: &self.1.program,
                    args: &self.1.args,
                    directory: context.adapter.directory,
                    env: &[],
                    stdin: None,
                    log_stdout: true,
                },
            )
            .await;
        Ok(ExecutionResult {
            outcome: outcome(result)?,
            test_report: None,
        })
    }
}

/// Select the event producer for an admitted builtin test check.
pub(in crate::checks) enum BuiltinRunner {
    Nextest(RustNextestAdapter),
    Vitest(VitestAdapter),
}

/// Run a builtin and retain its observed cases independently of the process exit.
pub(in crate::checks) struct BuiltinAdapter<'a>(pub &'a Definition, pub BuiltinRunner);

#[async_trait::async_trait]
impl CheckAdapter for BuiltinAdapter<'_> {
    fn definition(&self) -> &Definition {
        self.0
    }

    async fn execute(
        &self,
        context: &ExecutionContext<'_>,
        request: &Invocation,
    ) -> Result<ExecutionResult, AdapterError> {
        let selection = match (&self.1, &request.select) {
            (BuiltinRunner::Vitest(_), Selector::Case(super::CaseAddress::Ids { ids })) => {
                forge_checks::adapter::vitest_cases(ids)?
            }
            (BuiltinRunner::Nextest(_), Selector::Filter { .. })
            | (BuiltinRunner::Vitest(_), _) => Default::default(),
            (BuiltinRunner::Nextest(_), selector) => selector.nextest_selection()?,
        };
        let mut events =
            TestEventSink::new(selection.clone(), &context.adapter.scratch.join("cases"))?;
        let mut progress = events.progress_subscribe();
        let result = {
            let run = async {
                match &self.1 {
                    BuiltinRunner::Nextest(adapter) => {
                        adapter
                            .run_selected(
                                &context.adapter,
                                &selection,
                                Some(&request.select),
                                &mut events,
                            )
                            .await
                    }
                    BuiltinRunner::Vitest(adapter) => {
                        let file = match &request.select {
                            Selector::All | Selector::Case(super::CaseAddress::Ids { .. }) => None,
                            Selector::File { path } => Some(
                                super::confined(context.adapter.workspace, path, true).map_err(
                                    |error| AdapterError::Selection(format!("{error:#}")),
                                )?,
                            ),
                            Selector::Package { .. }
                            | Selector::Filter { .. }
                            | Selector::Case(super::CaseAddress::InFile { .. }) => {
                                return Err(AdapterError::Selection(
                                    "unsupported Vitest selector".into(),
                                ));
                            }
                        };
                        adapter
                            .run_selected(
                                &context.adapter,
                                file.as_deref(),
                                &selection,
                                &mut events,
                            )
                            .await
                    }
                }
            };
            tokio::pin!(run);
            loop {
                tokio::select! {
                    result = &mut run => break result,
                    changed = progress.changed() => {
                        if changed.is_ok() {
                            context.progress.publish(progress.borrow_and_update().clone());
                        }
                    }
                }
            }
        };
        if let Err(error) = &result {
            events.failure(error);
        }
        context.progress.publish(events.progress());
        let report = events.finish(
            result.as_ref().ok().copied(),
            matches!(result, Err(AdapterError::Cancelled)),
        );
        let outcome = outcome(result)?;
        Ok(ExecutionResult {
            outcome,
            test_report: Some(report),
        })
    }
}

fn outcome(result: Result<RunExit, AdapterError>) -> Result<Outcome, AdapterError> {
    Ok(match result {
        Ok(exit) if exit.code.is_none() => Outcome::Terminated,
        Ok(exit) => Outcome::Exited(exit),
        Err(AdapterError::Cancelled) => Outcome::Cancelled,
        Err(AdapterError::Timeout | AdapterError::InactivityTimeout) => Outcome::TimedOut,
        Err(error @ (AdapterError::Launch(_) | AdapterError::ToolLaunch { .. })) => {
            Outcome::LaunchFailed(error.to_string())
        }
        Err(error @ (AdapterError::Storage(_) | AdapterError::Process(_))) => return Err(error),
        Err(
            error @ (AdapterError::Unsupported(_)
            | AdapterError::Protocol(_)
            | AdapterError::Selection(_)
            | AdapterError::Command { .. }),
        ) => Outcome::RunnerFailed(error),
    })
}
