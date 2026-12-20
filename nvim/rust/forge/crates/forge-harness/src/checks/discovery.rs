//! Execute owner-admitted discovery using the selected check configuration.

use super::{
    CheckCategory, CheckRunner, CheckSupervisor, ConfigSnapshot,
    adapter::{
        AdapterContext, AdapterProcesses, CategoryAdapter, CheckDiscoverRequest, DiscoverRequest,
        Discovery,
    },
};
use crate::error::{Context, Result, ensure};
use forge_exchange::checks::planned::inputs::validate_context;
use tokio::sync::watch;

pub(super) use forge_checks::DiscoveryInputs;
/// Capture task enablement independently of trigger matching and reviewer exclusions.
pub(crate) fn capture(runner: &CheckSupervisor, task_id: Option<&str>) -> Result<DiscoveryInputs> {
    Ok(DiscoveryInputs {
        snapshot: super::load_effective(&runner.workspace, &runner.data_root)?,
        task_id: task_id.map(str::to_owned),
        overrides: runner.overrides(task_id)?,
    })
}

/// Require a prepared run to match the task settings captured during preparation.
pub(super) fn for_run(
    runner: &CheckSupervisor,
    run: &super::PreparedCheckRun,
) -> Result<DiscoveryInputs> {
    let workspace = std::path::Path::new(&run.workspace);
    let inputs = if workspace == runner.workspace {
        capture(runner, run.context.task_id.as_deref())?
    } else {
        DiscoveryInputs {
            snapshot: super::load_effective(workspace, &runner.data_root)?,
            task_id: None,
            overrides: Default::default(),
        }
    };
    validate_context(&inputs, &run.context)?;
    Ok(inputs)
}

/// Reject changed definitions, helpers, or task settings without resampling workspace ignores.
pub(super) fn validate(inputs: &DiscoveryInputs, runner: &CheckSupervisor) -> Result<()> {
    ensure!(
        inputs.snapshot.digest == ConfigSnapshot::load(&runner.workspace)?.digest
            && inputs.overrides == runner.overrides(inputs.task_id.as_deref())?,
        "check configuration, helpers, or task settings changed during discovery; discover again"
    );
    Ok(())
}

/// Get whether the captured task enables this configured definition.
fn enabled(inputs: &DiscoveryInputs, definition: &super::CheckDefinition) -> bool {
    inputs
        .overrides
        .enabled
        .get(&definition.id)
        .copied()
        .unwrap_or(definition.enabled)
}

/// Collect discovery under one deadline and preserve process collection on cancellation.
pub(super) async fn discover(
    runner: &CheckSupervisor,
    inputs: &DiscoveryInputs,
    request: CheckDiscoverRequest,
    deadline: tokio::time::Instant,
    mut cancelled: watch::Receiver<bool>,
    resources: super::supervisor::CheckProcessResources<'_>,
) -> Result<Discovery> {
    let (stop, stopped) = watch::channel(false);
    let scratch = tempfile::tempdir_in(&runner.root)?;
    let processes = AdapterProcesses::new(stopped, deadline)
        .owner_bind(Some(resources.owner.clone()))
        .collection_bind(resources.collection.clone());
    let operation = collect(runner, inputs, request, &processes, scratch.path());
    tokio::pin!(operation);
    tokio::select! {
        biased;
        _ = async { let _ = cancelled.wait_for(|value| *value).await; } => {
            stop.send_replace(true);
            let failure = crate::error::HarnessError::Rejected("test discovery cancelled".into());
            match operation.await {
                Ok(_) => Err(failure),
                Err(error) => Err(failure.with_secondary(error)),
            }
        }
        _ = tokio::time::sleep_until(deadline) => {
            stop.send_replace(true);
            let failure = crate::error::HarnessError::from(super::adapter::AdapterError::Timeout);
            match operation.await {
                Ok(_) => Err(failure),
                Err(error) => Err(failure.with_secondary(error)),
            }
        }
        () = processes.watchdog().expired() => {
            stop.send_replace(true);
            let failure = crate::error::HarnessError::from(super::adapter::AdapterError::InactivityTimeout);
            match operation.await {
                Ok(_) => Err(failure),
                Err(error) => Err(failure.with_secondary(error)),
            }
        }
        result = &mut operation => result,
    }
}

/// Reject stale inputs before exposing a discovered tree to its caller.
async fn collect(
    runner: &CheckSupervisor,
    inputs: &DiscoveryInputs,
    request: CheckDiscoverRequest,
    processes: &AdapterProcesses,
    scratch: &std::path::Path,
) -> Result<Discovery> {
    validate(inputs, runner)?;
    let definition = inputs
        .snapshot
        .config
        .definitions
        .iter()
        .find(|definition| definition.id == request.check)
        .context("unknown discovery check")?;
    ensure!(enabled(inputs, definition), "discovery check is disabled");
    ensure!(
        definition.category == CheckCategory::Test,
        "discovery requires a test category"
    );
    let adapter = match &definition.runner {
        CheckRunner::Adapter(options) => {
            match forge_check_adapters::build(options, CheckCategory::Test)? {
                CategoryAdapter::Test(adapter) => adapter,
                CategoryAdapter::Diagnostics(_) | CategoryAdapter::Format(_) => {
                    crate::error::bail!("discovery requires a test adapter")
                }
            }
        }
        CheckRunner::Command(_) => {
            crate::error::bail!("discovery requires a test adapter, not a plain command")
        }
    };
    let workspace = runner.workspace.canonicalize()?;
    let directory = workspace
        .join(super::config::relative_path(&definition.directory)?)
        .canonicalize()?;
    ensure!(
        directory.starts_with(&workspace),
        "check directory escapes the project"
    );
    let context = AdapterContext {
        workspace: &workspace,
        directory: &directory,
        processes,
        scratch,
    };
    let result = adapter
        .discover(
            &context,
            &DiscoverRequest {
                within: request.within,
                files: request.files,
                mode: request.mode,
            },
        )
        .await?;
    validate(inputs, runner)?;
    Ok(result)
}
