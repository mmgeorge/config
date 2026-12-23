//! Resolve plan coverage under the admitted run's existing process and repository ownership.

use super::PlannedInventory;
use crate::error::{Context, Result, ensure};
use crate::session::checks::adapter::{CheckDiscoverRequest, DiscoverMode, Discovery};
use crate::session::checks::discovery::DiscoveryInputs;
use crate::session::checks::supervisor::{CheckCancellation, CheckDeadline, CheckProcessResources};
use crate::session::checks::{
    CheckSelection, CheckState, CheckSupervisor, ConfigSnapshot, PreparedCheckRun,
};

/// Distinguish cancellation, which already collected owned processes, from a discovery result.
enum OwnedDiscovery {
    Finished(Result<Discovery, crate::session::checks::owner::CheckOwnerFailure>),
    Cancelled,
}

/// Discover every participating check before choosing any per-check execution selection.
pub(in crate::session::checks) async fn resolve_run(
    supervisor: &CheckSupervisor,
    run: &mut PreparedCheckRun,
    deadline: CheckDeadline,
    inputs: &DiscoveryInputs,
    cancelled: &CheckCancellation,
    external: Option<&tokio::sync::watch::Receiver<bool>>,
    processes: CheckProcessResources<'_>,
) -> Result<()> {
    let expected = run.context.snapshot.clone();
    let current = ConfigSnapshot::load(&supervisor.workspace)?;
    ensure!(
        expected.digest == current.digest && expected.helper_digest == current.helper_digest,
        "check configuration or helpers changed before planned test resolution"
    );
    validate_inputs(supervisor, run, inputs)?;
    let scopes = run
        .planned_tests
        .as_ref()
        .context("planned inventory missing")?
        .test_scopes()
        .clone();
    let captured = super::inputs::ResolutionInputs::capture(
        &supervisor.session_id,
        &supervisor.workspace,
        run,
        inputs.clone(),
        scopes,
    )?;
    let participants: Vec<String> = captured
        .participants()
        .into_iter()
        .map(str::to_owned)
        .collect();
    run.planned_tests
        .as_mut()
        .context("planned inventory missing")?
        .bind_inputs(captured)?;
    let mut inventories = Vec::new();

    // Discover inside the run reservation; acquiring a separate discovery reservation would deadlock.
    if run
        .planned_tests
        .as_ref()
        .context("planned inventory missing")?
        .needs_discovery()
    {
        for check in participants {
            deadline.check()?;
            let request = |mode| CheckDiscoverRequest {
                check: check.clone(),
                files: Vec::new(),
                within: Vec::new(),
                mode,
            };
            let OwnedDiscovery::Finished(result) = discover_owned(
                supervisor,
                inputs,
                request(DiscoverMode::Exact),
                deadline,
                cancelled,
                external,
                processes,
            )
            .await
            else {
                run.interrupt();
                return Ok(());
            };
            let mut inventory = PlannedInventory::new(check.clone(), result)?;
            if inventory.needs_locations() {
                deadline.check()?;
                let OwnedDiscovery::Finished(result) = discover_owned(
                    supervisor,
                    inputs,
                    request(DiscoverMode::Static),
                    deadline,
                    cancelled,
                    external,
                    processes,
                )
                .await
                else {
                    run.interrupt();
                    return Ok(());
                };
                inventory.supplement(result);
            }
            inventories.push(inventory);
        }
    }

    // Keep the selected commands bound to the configuration used for discovery.
    let current = ConfigSnapshot::load(&supervisor.workspace)?;
    validate_inputs(supervisor, run, inputs)?;
    let planned = run
        .planned_tests
        .as_mut()
        .context("planned inventory missing")?;
    planned.resolve(run.id.clone(), &inventories, &expected.config);
    deadline.check()?;
    if expected.digest != current.digest || expected.helper_digest != current.helper_digest {
        planned.invalidate("Check configuration or helpers changed during planned test resolution. Run Check again.".into());
        return Ok(());
    }
    let selections = planned.selections();
    if selections.is_empty()
        && !planned
            .test_scopes()
            .values()
            .any(|scope| *scope == crate::session::planning::PlanTestScope::WholeSuite)
    {
        return Ok(());
    }
    let mut requested = std::collections::BTreeSet::new();
    for definition in &expected.config.definitions {
        let enabled = run
            .context
            .overrides
            .get(&definition.id)
            .copied()
            .unwrap_or(definition.enabled);
        if enabled
            && run
                .commands
                .iter()
                .any(|command| command.selected && command.context.definition_id == definition.id)
        {
            requested.insert(definition.id.clone());
        }
    }
    requested.extend(selections.keys().cloned());
    let mut scopes = std::collections::BTreeMap::new();
    for id in &requested {
        if planned.scope(id) == crate::session::planning::PlanTestScope::WholeSuite {
            scopes.insert(id.clone(), CheckSelection::All);
        } else if let Some(selection) = selections.get(id) {
            scopes.insert(
                id.clone(),
                CheckSelection::Tests {
                    tests: selection.clone(),
                },
            );
        }
    }
    // Exact discovery identifies the owners of the requested cases. Admit their
    // dependencies through the same resolver used for explicitly named checks.
    let prepared = supervisor.prepare_plan(
        expected,
        crate::session::checks::CheckAdmission {
            owner: (*run.owner).clone(),
            request: crate::session::checks::RunRequest::Selected(
                crate::session::checks::SelectedChecks {
                    ids: requested.into_iter().collect(),
                    selections: scopes,
                    ..Default::default()
                },
            ),
            overrides: run.context.overrides.clone(),
            task_overrides: run.context.task_overrides.clone(),
            inventory: crate::session::checks::ChangeInventory::Known(
                run.context.changed_files.clone(),
            ),
            shell: run.shell,
            trigger: run.context.trigger.clone(),
            task_id: run.context.task_id.clone(),
            revision: run.revision,
        },
    )?;
    let prepared = supervisor.continue_attempt(&run.clone().into_record(), prepared)?;
    run.commands = supervisor.resolve(prepared).await?.commands;
    Ok(())
}

/// Collect each discovery under the parent run's existing ownership and absolute deadline.
async fn discover_owned(
    supervisor: &CheckSupervisor,
    inputs: &DiscoveryInputs,
    request: CheckDiscoverRequest,
    deadline: CheckDeadline,
    cancelled: &CheckCancellation,
    external: Option<&tokio::sync::watch::Receiver<bool>>,
    processes: CheckProcessResources<'_>,
) -> OwnedDiscovery {
    let (stop, stopped) = tokio::sync::watch::channel(false);
    let operation = crate::session::checks::discovery::discover(
        supervisor,
        inputs,
        request,
        deadline.instant(),
        stopped,
        processes,
    );
    tokio::pin!(operation);
    let result = tokio::select! {
        biased;
        _ = cancelled.wait(external.cloned()) => {
            stop.send_replace(true);
            let _ = operation.await;
            OwnedDiscovery::Cancelled
        }
        result = &mut operation => OwnedDiscovery::Finished(result.map_err(crate::session::checks::owner::CheckOwnerFailure::Worker)),
    };
    if !processes.collection.confirm().await {
        return OwnedDiscovery::Finished(Err(
            crate::session::checks::owner::CheckOwnerFailure::Worker(
                crate::error::HarnessError::Rejected(
                    "test discovery process collection failed".into(),
                ),
            ),
        ));
    }
    result
}

/// Record observed cases against the admitted configuration.
pub(in crate::session::checks) fn finish_run(
    supervisor: &CheckSupervisor,
    run: &mut PreparedCheckRun,
    inputs: &DiscoveryInputs,
) -> Result<()> {
    validate_inputs(supervisor, run, inputs)?;
    let current = ConfigSnapshot::load(&supervisor.workspace)?;
    let planned = run
        .planned_tests
        .as_mut()
        .context("planned inventory missing")?;
    planned.record_results(&run.commands);
    if current.digest != run.context.snapshot.digest
        || current.helper_digest != run.context.snapshot.helper_digest
    {
        planned.invalidate("Check configuration or helpers changed after planned test resolution. Run Check again.".into());
    }
    Ok(())
}

/// Invalidate the whole plan attempt when task settings or configuration change in flight.
pub(in crate::session::checks) fn validate_inputs(
    supervisor: &CheckSupervisor,
    run: &mut PreparedCheckRun,
    inputs: &DiscoveryInputs,
) -> Result<()> {
    let validation =
        crate::session::checks::discovery::validate(inputs, supervisor).and_then(|()| {
            if let Some(inputs) = run
                .planned_tests
                .as_ref()
                .and_then(super::PlannedTestExecution::inputs)
            {
                crate::session::checks::discovery::validate(
                    inputs.validated_discovery(&run.context)?,
                    supervisor,
                )?;
            }
            Ok(())
        });
    if let Err(error) = validation {
        if let Some(planned) = &mut run.planned_tests {
            planned.invalidate(format!("{error:#}"));
        }
        return Err(crate::session::checks::failure::CheckFailure::classified(
            CheckState::Failed,
            error,
        ));
    }
    Ok(())
}
