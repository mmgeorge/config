use super::{Definition, Invocation, ScopeBinding, Selector};
use crate::session::checks::{
    adapter::{
        AdapterContext, AdapterError, AdapterProcesses, AdapterProgress, AdapterResult,
        DiagnosticAdapter, FormatAdapter, PathSelection, ProcessSpec, RunExit, RustNextestAdapter,
        VitestAdapter,
        events::{DiagnosticResult, DiagnosticSink, FormatOperation, FormatSink, TestEventSink},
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

/// Bind check execution to Forge-owned processes and progress delivery.
pub(in crate::session::checks) struct ExecutionContext<'a> {
    pub ticket: Option<&'a crate::session::checks::serial_group::Ticket>,
    pub executor: &'a dyn CheckCommandExecutor,
    pub adapter: AdapterContext<'a>,
    pub progress: &'a tokio::sync::watch::Sender<Option<AdapterProgress>>,
    pub setup: &'a tokio::sync::watch::Sender<Option<String>>,
}

/// Retain the process result independently of observed adapter results.
pub(in crate::session::checks) struct ExecutionResult {
    pub outcome: Outcome,
    pub report: Option<AdapterResult>,
}

/// Distinguish process failures from a command that exits unsuccessfully.
pub(in crate::session::checks) enum Outcome {
    Exited(RunExit),
    Terminated,
    LaunchFailed(String),
    TimedOut,
    Cancelled,
    RunnerFailed(AdapterError),
}

/// Execute one already validated operation under the check's owner.
#[async_trait::async_trait]
pub(in crate::session::checks) trait CheckAdapter: Send + Sync {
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
pub(in crate::session::checks) async fn execute_with_before(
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
            crate::session::checks::invocation::display(program, args)
        );
        let directory = super::confined(context.adapter.workspace, directory, false)
            .map_err(|error| AdapterError::selection_source(label.clone(), error))?;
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
            report: None,
        });
    }
    if backend.definition().before().len() != 0 {
        context.setup.send_replace(None);
    }
    backend.execute(context, request).await
}

/// Run configured argv with closed stdin and capture its logs without a wire protocol.
pub(in crate::session::checks) struct CommandAdapter<'a>(
    pub &'a Definition,
    pub &'a CheckInvocation,
);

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
            report: None,
        })
    }
}

impl ExecutionContext<'_> {
    /// Forward live updates while keeping execution under the supervisor's cancellation scope.
    async fn observe<T: Clone + Send + Sync>(
        &self,
        run: impl Future<Output = Result<RunExit, AdapterError>> + Send,
        mut progress: tokio::sync::watch::Receiver<T>,
        wrap: fn(T) -> AdapterProgress,
    ) -> Result<RunExit, AdapterError> {
        tokio::pin!(run);
        loop {
            tokio::select! {
                result = &mut run => return result,
                Ok(()) = progress.changed() => {
                    self.progress.send_replace(Some(wrap(progress.borrow_and_update().clone())));
                }
            }
        }
    }
}

/// Keep file status and progress for an explicit check or fix.
pub(in crate::session::checks) struct FormatCheck<'a>(
    pub &'a Definition,
    pub Box<dyn FormatAdapter>,
);

#[async_trait::async_trait]
impl CheckAdapter for FormatCheck<'_> {
    fn definition(&self) -> &Definition {
        self.0
    }

    async fn execute(
        &self,
        context: &ExecutionContext<'_>,
        request: &Invocation,
    ) -> Result<ExecutionResult, AdapterError> {
        let selection = match &request.select {
            Selector::All => PathSelection::default(),
            Selector::File(files) => PathSelection {
                paths: files.values().to_vec(),
            },
            _ => return Err(AdapterError::Unsupported("expected all or file".into())),
        };
        let operation = if request.operation == super::Operation::Fix {
            FormatOperation::Apply
        } else {
            FormatOperation::Check
        };
        let mut events = FormatSink::new(operation, selection.clone())?;
        let progress = events.progress_subscribe();
        let run = match operation {
            FormatOperation::Check => self.1.check(&context.adapter, &selection, &mut events),
            FormatOperation::Apply => self.1.apply(&context.adapter, &selection, &mut events),
        };
        let result = context
            .observe(run, progress, AdapterProgress::Format)
            .await;
        if let Err(error) = &result {
            events.failure(error);
        }
        context
            .progress
            .send_replace(Some(AdapterProgress::Format(events.progress())));
        let report = events.finish(
            result.as_ref().ok().copied(),
            matches!(result, Err(AdapterError::Cancelled)),
        );
        Ok(ExecutionResult {
            outcome: outcome(result)?,
            report: Some(AdapterResult::Format(report)),
        })
    }
}

/// Run a saved diagnostic check with its target selection already resolved by the catalog.
pub(in crate::session::checks) struct DiagnosticCheck<'a>(
    pub &'a Definition,
    pub DiagnosticAdapter,
);

#[async_trait::async_trait]
impl CheckAdapter for DiagnosticCheck<'_> {
    fn definition(&self) -> &Definition {
        self.0
    }

    async fn execute(
        &self,
        context: &ExecutionContext<'_>,
        request: &Invocation,
    ) -> Result<ExecutionResult, AdapterError> {
        let selection = PathSelection::default();
        let mut events = DiagnosticSink::new(self.1.category(), selection.clone())?;
        let progress = events.progress_subscribe();
        let result = context
            .observe(
                async {
                    if request.operation == super::Operation::Fix {
                        self.1.fix(&context.adapter, &selection, &mut events).await
                    } else {
                        self.1.run(&context.adapter, &selection, &mut events).await
                    }
                },
                progress,
                AdapterProgress::Diagnostics,
            )
            .await;
        let (progress, report) = finish_diagnostics(events, &result);
        context.progress.send_replace(Some(progress));
        Ok(ExecutionResult {
            outcome: outcome(result)?,
            report: Some(AdapterResult::Diagnostics(report)),
        })
    }
}

/// Retain partial findings and final counts even on cancellation or protocol failure.
pub(in crate::session::checks) fn finish_diagnostics(
    mut events: DiagnosticSink,
    result: &Result<RunExit, AdapterError>,
) -> (AdapterProgress, DiagnosticResult) {
    if let Err(error) = result {
        events.failure(error);
    }
    let progress = AdapterProgress::Diagnostics(events.progress());
    let report = events.finish(
        result.as_ref().ok().copied(),
        matches!(result, Err(AdapterError::Cancelled)),
    );
    (progress, report)
}

/// Select the event producer for an admitted builtin test check.
pub(in crate::session::checks) enum BuiltinRunner {
    Nextest(RustNextestAdapter),
    Vitest(VitestAdapter),
}

/// Run a builtin and retain its observed cases independently of the process exit.
pub(in crate::session::checks) struct BuiltinAdapter<'a>(pub &'a Definition, pub BuiltinRunner);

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
            (BuiltinRunner::Nextest(_), Selector::Filter(_)) | (BuiltinRunner::Vitest(_), _) => {
                Default::default()
            }
            (BuiltinRunner::Nextest(_), selector) => selector.nextest_selection()?,
        };
        let mut events =
            TestEventSink::new(selection.clone(), &context.adapter.scratch.join("cases"))?;
        let progress = events.progress_subscribe();
        let result = {
            let run = async {
                match &self.1 {
                    BuiltinRunner::Nextest(adapter) => {
                        if let Some(ticket) = context.ticket
                            && let Some(workers) = ticket.workers()
                        {
                            return adapter
                                .run_scheduled(
                                    &context.adapter,
                                    &selection,
                                    Some(&request.select),
                                    &mut events,
                                    |cases| async move {
                                        ticket.release();
                                        tokio::select! {
                                            biased;
                                            error = context.adapter.processes.interrupted() => Err(error),
                                            permit = workers.acquire(cases) => Ok(permit),
                                        }
                                    },
                                )
                                .await;
                        }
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
                        let files = request
                            .select
                            .paths()
                            .unwrap_or_default()
                            .iter()
                            .map(|path| {
                                super::confined(context.adapter.workspace, path, true).map_err(
                                    |error| AdapterError::selection_source(path.clone(), error),
                                )
                            })
                            .collect::<Result<Vec<_>, _>>()?;
                        adapter
                            .run_scoped(
                                &context.adapter,
                                &files,
                                request.select.filters().unwrap_or_default(),
                                &selection,
                                &mut events,
                            )
                            .await
                    }
                }
            };
            context.observe(run, progress, AdapterProgress::Tests).await
        };
        if let Err(error) = &result {
            events.failure(error);
        }
        context
            .progress
            .send_replace(Some(AdapterProgress::Tests(events.progress())));
        let report = events.finish(
            result.as_ref().ok().copied(),
            matches!(result, Err(AdapterError::Cancelled)),
        );
        let outcome = outcome(result)?;
        Ok(ExecutionResult {
            outcome,
            report: Some(AdapterResult::Tests(report)),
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
        Err(
            error @ (AdapterError::Storage(_)
            | AdapterError::Process(_)
            | AdapterError::Source { .. }
            | AdapterError::Combined { .. }),
        ) => return Err(error),
        Err(
            error @ (AdapterError::Unsupported(_)
            | AdapterError::Protocol(_)
            | AdapterError::ProtocolSource { .. }
            | AdapterError::Selection(_)
            | AdapterError::SelectionSource { .. }
            | AdapterError::Command { .. }),
        ) => Outcome::RunnerFailed(error),
    })
}
