//! Execute owner-admitted discovery using the selected check configuration.

use super::{
    CheckCategory, CheckRunner, CheckSupervisor, ConfigSnapshot,
    adapter::{
        AdapterContext, AdapterProcesses, CategoryAdapter, CheckDiscoverRequest, DiscoverRequest,
        Discovery,
    },
};
use anyhow::{Context, Result, ensure};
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
    let inputs = capture(runner, run.context.task_id.as_deref())?;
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
    process_owner: Option<std::sync::Arc<dyn forge_process::process::ProcessOwner>>,
) -> Result<Discovery> {
    let (stop, stopped) = watch::channel(false);
    let scratch = tempfile::tempdir_in(&runner.root)?;
    let processes = AdapterProcesses::new(
        CheckCategory::Test,
        stopped,
        deadline,
        scratch.path().join("discovery.output"),
    )
    .owner_bind(process_owner);
    let operation = collect(runner, inputs, request, &processes, scratch.path());
    tokio::pin!(operation);
    tokio::select! {
        biased;
        _ = async { let _ = cancelled.wait_for(|value| *value).await; } => {
            let _ = stop.send(true);
            let _ = operation.await;
            anyhow::bail!("test discovery cancelled");
        }
        _ = tokio::time::sleep_until(deadline) => {
            let _ = stop.send(true);
            let _ = operation.await;
            anyhow::bail!("test discovery exceeded its tool timeout");
        }
        () = processes.watchdog().expired() => {
            stop.send_replace(true);
            let _ = operation.await;
            Err(super::adapter::AdapterError::InactivityTimeout.into())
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
                    anyhow::bail!("discovery requires a test adapter")
                }
            }
        }
        CheckRunner::Command(_) => {
            anyhow::bail!("discovery requires a test adapter, not a plain command")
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

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn retained_configuration_applies_only_effective_preferences_without_reordering() -> Result<()>
    {
        let snapshot = ConfigSnapshot {
            digest: "configuration".into(),
            config: serde_json::from_value(serde_json::json!({
                "alpha": {"action": {"category": "custom", "command": ["unused"]}},
                "beta": {"action": {"category": "custom", "command": ["unused"]}}
            }))?,
            helper_digest: [(".forge/checks/helper.nu".into(), "original".into())].into(),
            explicit: Some(Vec::new()),
        };
        let inputs = DiscoveryInputs {
            snapshot,
            task_id: Some("task".into()),
            overrides: crate::checks::CheckOverrides {
                auto: [("alpha".into(), true)].into(),
                scopes: [("beta".into(), crate::checks::CheckScope::Paths)].into(),
                ..Default::default()
            },
        };
        let mut context = crate::checks::model::CheckRunContext {
            automatic: true,
            trigger: "selection".into(),
            task_id: inputs.task_id.clone(),
            snapshot: inputs.snapshot.clone(),
            overrides: Default::default(),
            task_overrides: inputs.overrides.clone(),
            changed_files: Vec::new(),
        };
        context.snapshot.config.definitions[0].auto = true;
        context.snapshot.config.definitions[1].scope = crate::checks::CheckScope::Paths;
        validate_context(&inputs, &context)?;

        context.snapshot.config.definitions.reverse();
        assert!(validate_context(&inputs, &context).is_err());
        context.snapshot.config.definitions.reverse();

        context.snapshot.config.definitions[1].enabled = false;
        assert!(validate_context(&inputs, &context).is_err());
        context.snapshot.config.definitions[1].enabled = true;
        context.snapshot.helper_digest.clear();
        assert!(validate_context(&inputs, &context).is_err());
        Ok(())
    }
}
