use super::{Builtin, Definition, Invocation, ScopeBinding, Selector};
use crate::session::checks::{
    adapter::{
        AdapterConfig, AdapterContext, AdapterError, AdapterProcesses, AdapterProgress,
        AdapterResult, CargoAdapter, PathSelection, ProcessSpec, RunExit, RustFormatAdapter,
        RustNextestAdapter, TestSelection, VitestAdapter,
        events::{DiagnosticSink, FormatOperation, FormatSink, TestEventSink},
    },
    invocation::CheckInvocation,
    model::CheckCommand,
};
use std::path::PathBuf;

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
    pub(crate) ticket: Option<&'a crate::session::checks::serial_group::Ticket>,
    pub(crate) executor: &'a dyn CheckCommandExecutor,
    pub(crate) adapter: AdapterContext<'a>,
    pub(crate) progress: &'a tokio::sync::watch::Sender<Option<AdapterProgress>>,
    pub(crate) setup: &'a tokio::sync::watch::Sender<Option<String>>,
}

/// Retain the process result independently of observed adapter results.
pub(in crate::session::checks) struct ExecutionResult {
    pub(crate) outcome: Outcome,
    pub(crate) report: Option<AdapterResult>,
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

/// Run setup commands in order, then the admitted check's own command or builtin adapter.
pub(in crate::session::checks) async fn execute(
    definition: &Definition,
    command: &CheckCommand,
    context: &ExecutionContext<'_>,
) -> Result<ExecutionResult, AdapterError> {
    if let Some(stopped) = run_setup(definition, context).await? {
        return Ok(stopped);
    }
    let request = &command.selection;
    if let Some(argv) = &command.invocation {
        return run_command(argv, context).await;
    }
    match definition.builtin() {
        Some(Builtin::RustNextest) => run_nextest(request, context).await,
        Some(Builtin::Vitest) => run_vitest(request, context).await,
        _ => match definition.cargo_config(&request.select)? {
            AdapterConfig::RustBuild(options) => {
                run_diagnostics(CargoAdapter::Build(options), request, context).await
            }
            AdapterConfig::RustCheck(options) => {
                run_diagnostics(CargoAdapter::Check(options), request, context).await
            }
            AdapterConfig::RustClippy(options) => {
                run_diagnostics(CargoAdapter::Clippy(options), request, context).await
            }
            AdapterConfig::RustFormat(options) => {
                run_format(RustFormatAdapter::new(options), request, context).await
            }
        },
    }
}

/// Collect each setup command before the next one, and get the result of one that stops the check.
async fn run_setup(
    definition: &Definition,
    context: &ExecutionContext<'_>,
) -> Result<Option<ExecutionResult>, AdapterError> {
    let processes = context.adapter.processes;
    for (index, (argv, directory)) in definition.before().enumerate() {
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
        return Ok(Some(ExecutionResult {
            outcome,
            report: None,
        }));
    }
    if definition.before().len() != 0 {
        context.setup.send_replace(None);
    }
    Ok(None)
}

/// Run configured argv with closed stdin and capture its logs without a wire protocol.
async fn run_command(
    argv: &CheckInvocation,
    context: &ExecutionContext<'_>,
) -> Result<ExecutionResult, AdapterError> {
    let result = context
        .executor
        .execute(
            context.adapter.processes,
            ProcessSpec {
                program: &argv.program,
                args: &argv.args,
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

/// Keep file status and progress for an explicit check or fix.
async fn run_format(
    adapter: RustFormatAdapter,
    request: &Invocation,
    context: &ExecutionContext<'_>,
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
    let mut events = FormatSink::new(operation);
    let progress = events.progress_subscribe();
    let run = adapter.run(&context.adapter, &selection, &mut events, operation);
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

/// Retain partial findings and final counts even on cancellation or protocol failure.
async fn run_diagnostics(
    adapter: CargoAdapter,
    request: &Invocation,
    context: &ExecutionContext<'_>,
) -> Result<ExecutionResult, AdapterError> {
    let mut events = DiagnosticSink::new();
    let progress = events.progress_subscribe();
    let run = adapter.run(&context.adapter, &mut events, request.operation);
    let result = context
        .observe(run, progress, AdapterProgress::Diagnostics)
        .await;
    if let Err(error) = &result {
        events.failure(error);
    }
    context
        .progress
        .send_replace(Some(AdapterProgress::Diagnostics(events.progress())));
    let report = events.finish(
        result.as_ref().ok().copied(),
        matches!(result, Err(AdapterError::Cancelled)),
    );
    Ok(ExecutionResult {
        outcome: outcome(result)?,
        report: Some(AdapterResult::Diagnostics(report)),
    })
}

/// Run the selected cases, releasing Cargo's build queue after archiving when the run shares it.
async fn run_nextest(
    request: &Invocation,
    context: &ExecutionContext<'_>,
) -> Result<ExecutionResult, AdapterError> {
    let selection = match &request.select {
        Selector::Filter(_) => TestSelection::default(),
        selector => selector.nextest_selection()?,
    };
    let selector = Some(&request.select);
    let mut events = TestEventSink::new(selection.clone());
    let progress = events.progress_subscribe();
    let run = async {
        let Some((ticket, workers)) = context
            .ticket
            .and_then(|ticket| Some((ticket, ticket.workers()?)))
        else {
            return RustNextestAdapter
                .run_selected(&context.adapter, &selection, selector, &mut events)
                .await;
        };
        let ready = |cases| async move {
            ticket.release();
            tokio::select! {
                biased;
                error = context.adapter.processes.interrupted() => Err(error),
                permit = workers.acquire(cases) => Ok(permit),
            }
        };
        RustNextestAdapter
            .run_archived(&context.adapter, &selection, selector, &mut events, ready)
            .await
    };
    let result = context.observe(run, progress, AdapterProgress::Tests).await;
    finish_tests(events, result, context)
}

async fn run_vitest(
    request: &Invocation,
    context: &ExecutionContext<'_>,
) -> Result<ExecutionResult, AdapterError> {
    let selection = match &request.select {
        Selector::Case(super::CaseAddress::Ids { ids }) => {
            forge_checks::adapter::vitest_cases(ids)?
        }
        _ => TestSelection::default(),
    };
    let filters = request.select.filters().unwrap_or_default();
    let mut events = TestEventSink::new(selection.clone());
    let progress = events.progress_subscribe();
    let run = async {
        let files = selected_files(request, context)?;
        VitestAdapter
            .run_scoped(&context.adapter, &files, filters, &selection, &mut events)
            .await
    };
    let result = context.observe(run, progress, AdapterProgress::Tests).await;
    finish_tests(events, result, context)
}

/// Resolve selected files inside the workspace.
fn selected_files(
    request: &Invocation,
    context: &ExecutionContext<'_>,
) -> Result<Vec<PathBuf>, AdapterError> {
    request
        .select
        .paths()
        .unwrap_or_default()
        .iter()
        .map(|path| {
            super::confined(context.adapter.workspace, path, true)
                .map_err(|error| AdapterError::selection_source(path.clone(), error))
        })
        .collect()
}

/// Retain observed cases independently of the process exit.
fn finish_tests(
    mut events: TestEventSink,
    result: Result<RunExit, AdapterError>,
    context: &ExecutionContext<'_>,
) -> Result<ExecutionResult, AdapterError> {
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
    Ok(ExecutionResult {
        outcome: outcome(result)?,
        report: Some(AdapterResult::Tests(report)),
    })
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
