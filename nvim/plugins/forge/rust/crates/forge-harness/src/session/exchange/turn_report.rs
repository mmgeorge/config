//! Apply provider turn results and the tool actions accepted during that turn.

use super::*;
use crate::session::provider::threads::{
    MutationAdmission, SettlementCell, TurnMutationGuard, TurnMutationId, TurnMutationKind,
};

/// Retain turn metadata and the exact host actions still to settle.
pub(crate) struct PendingTurnActions {
    pub(crate) output: crate::session::provider::TurnReport,
    pub(crate) mode: PromptMode,
    pub(crate) expected_mutations: Vec<TurnMutationId>,
}

/// Apply rejected callback dispositions even to native snapshots captured before rejection.
fn discard_rejected_callbacks(
    output: &mut crate::session::provider::TurnReport,
    batches: &mut Vec<crate::session::provider::TurnUpdate>,
) {
    if !batches
        .iter()
        .any(crate::session::provider::TurnUpdate::is_rejected)
    {
        return;
    }
    let mut retained =
        crate::session::provider::TurnUpdate::merge_reports(batches).unwrap_or_default();
    retained.descendant_work_admitted |= output.descendant_work_admitted;
    retained.native = std::mem::take(&mut output.native);
    *output = retained;
    batches.retain(|batch| !batch.is_rejected());
}

/// List the file changes that must have a receipt before the turn settles.
fn expected_mutations(
    output: &crate::session::provider::TurnReport,
    batches: &[crate::session::provider::TurnUpdate],
) -> Result<Vec<TurnMutationId>> {
    let mut expected = Vec::new();
    for batch in batches {
        expected.extend((0..batch.report().host_file_changes.len()).map(|ordinal| {
            TurnMutationId {
                batch_revision: batch.revision,
                kind: TurnMutationKind::FileChange,
                ordinal,
            }
        }));
    }
    crate::error::ensure!(
        expected.len() == output.host_file_changes.len(),
        "host file effects do not match their retained batch provenance"
    );
    Ok(expected)
}

/// Omit a submission whose exact retained batch the editor already received.
fn clear_published_submission(
    output: &mut crate::session::provider::TurnReport,
    batches: &[crate::session::provider::TurnUpdate],
    cell: &SettlementCell,
) -> Result<()> {
    let Some(batch) = batches
        .iter()
        .rev()
        .find(|batch| batch.report().plan_submit.is_some())
    else {
        return Ok(());
    };
    let id = TurnMutationId {
        batch_revision: batch.revision,
        kind: TurnMutationKind::PlanSubmit,
        ordinal: 0,
    };
    if cell.mutation_published(id)? {
        output.plan_submit = None;
    }
    Ok(())
}

impl Session {
    /// Reserve a file callback before touching the exchange.
    pub(in crate::session) fn reserve_host_file_change(
        interaction: &Exchange,
        change: &crate::session::tools::lsp::HostFileChange,
        id: TurnMutationId,
        cell: &Arc<SettlementCell>,
    ) -> Result<Option<TurnMutationGuard>> {
        let mut guard = match cell.reserve_mutation(id)? {
            MutationAdmission::Apply(guard) => Some(guard),
            MutationAdmission::Applied => None,
        };
        if change.scope.thread().agent_id().as_str() != interaction.agent_id
            || change.scope.thread().session_id().as_str() != interaction.session_id
        {
            // The write may have committed before the change report reached the wrong interaction.
            if let Some(guard) = &mut guard {
                guard.begin_mutation();
            }
            crate::error::bail!("file effect does not belong to the active exchange");
        }
        Ok(guard)
    }

    /// Release the repository reservation only after the callback has a receipt.
    pub(in crate::session) fn commit_host_file_change(
        &mut self,
        change: &crate::session::tools::lsp::HostFileChange,
        guard: Option<TurnMutationGuard>,
        changed: bool,
    ) -> Result<()> {
        if let Some(mut guard) = guard {
            if changed {
                guard.begin_mutation();
            }
            guard.record_file_change()?;
        }
        self.record_lsp_edit(change);
        change.recorded()?;
        Ok(())
    }

    /// Apply turn metadata and file effects, then retain the IDs of expected host actions.
    pub(crate) fn apply_turn_result(
        &mut self,
        interaction: &mut Exchange,
        mut output: crate::session::provider::TurnReport,
        mut mode: PromptMode,
        task: Option<&crate::task::TaskPermit>,
        settlement: &Arc<SettlementCell>,
    ) -> Result<Box<PendingTurnActions>> {
        let mut batches = settlement.batches()?;
        discard_rejected_callbacks(&mut output, &mut batches);
        if matches!(mode, PromptMode::Plan | PromptMode::PlanDiscussion)
            && let Some(permit) = task
            && permit.validate(self.tasks.current()?.as_ref()).is_err()
        {
            output.plan_submit = None;
            output.lsp_edit_error = None;
            mode = PromptMode::Chat;
        }
        if let Some(context_usage) = output
            .context_usage
            .as_ref()
            .and_then(crate::session::ContextUsage::from_report)
        {
            self.record_context_usage(Some(context_usage))?;
        }
        if let Some(identity) = &output.provider_session_id {
            self.retain_session_identity(
                &crate::session::provider::ThreadIdentity::root(&self.info.id),
                identity,
            )?;
        }
        self.info.provider_checkpoint_id = output.provider_checkpoint_id.clone();
        if let Some(checkpoint) = &output.provider_checkpoint_id {
            interaction.provider_checkpoint_id = Some(checkpoint.clone());
        }
        if !output.runtime.provider.is_empty() {
            self.info.provider_label = output.runtime.provider.clone();
        }

        for batch in &batches {
            for (ordinal, change) in batch.report().host_file_changes.iter().enumerate() {
                let guard = Self::reserve_host_file_change(
                    interaction,
                    change,
                    TurnMutationId {
                        batch_revision: batch.revision,
                        kind: TurnMutationKind::FileChange,
                        ordinal,
                    },
                    settlement,
                )?;
                let changed = interaction.record_host_file_change(change)?;
                self.commit_host_file_change(change, guard, changed)?;
            }
        }

        if let Some(lsp_edit_error) = output.lsp_edit_error.take() {
            crate::error::bail!(lsp_edit_error);
        }

        clear_published_submission(&mut output, &batches, settlement)?;
        let expected_mutations = expected_mutations(&output, &batches)?;
        Ok(Box::new(PendingTurnActions {
            output,
            mode,
            expected_mutations,
        }))
    }
}

#[cfg(test)]
mod receipt_tests {
    use super::*;

    async fn started_receipt_exchange(
        live: &mut Session,
        text: &str,
    ) -> Result<(Exchange, crate::session::provider::TurnAddress)> {
        let mut exchange = live.test_open_exchange(text, 100).await?;
        let address = crate::history::test::allocate_fixture_turn(&live.store, &exchange, 100)?;
        let scope = address.scope.clone();
        let event = crate::session::provider::ProviderEvent::Turn {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            event: crate::session::provider::TurnEvent::Started(
                forge_provider_api::turn::TurnStarted::new(100),
            ),
        };
        {
            crate::session::fixture::start(&mut live.store, &mut exchange, &scope.into(), &event)?;
        }
        Ok((exchange, address))
    }

    /// Keep mutation exclusion after a failed save and acknowledge only the successful retry.
    #[tokio::test]
    async fn failed_file_change_save_retains_reservation_and_unsaved_state() -> Result<()> {
        let workspace = crate::session::test::repository();
        let data = tempfile::tempdir()?;
        let mut live = crate::session::test::fixture_state(workspace.path(), data.path());
        let (exchange, address) =
            started_receipt_exchange(&mut live, "Record committed rename").await?;
        let original_prompt = exchange.prompt.as_ptr();
        let mut active = crate::session::ActiveExchange::new(exchange);

        {
            let result = forge_provider_api::TurnResult::new(
                forge_exchange::turn::TurnOutcome::Completed {
                    stop_reason: forge_provider_api::turn::TurnEndReason::Normal,
                },
                150,
                None,
                Vec::new(),
                Vec::new(),
                Some(forge_provider_api::CheckpointId::new(
                    "committed-checkpoint",
                )?),
            )?;
            let completed = crate::session::provider::test_support::completed_turn(
                address.scope.clone(),
                result,
            )?;
            let event = crate::session::provider::test_support::native_event(
                address.scope.clone(),
                crate::session::provider::ProviderEvent::Turn {
                    thread_id: address.thread_id.clone(),
                    turn_id: address.turn_id.clone(),
                    event: crate::session::provider::TurnEvent::Completed(completed),
                },
            );
            let timeline = std::sync::Arc::clone(&live.view.timeline);
            let context = live.exchange_event_context(active.record(), &event, None, &[], None)?;
            let mut timeline = timeline.lock().unwrap();
            assert!(matches!(
                active.update(&mut timeline, |record| context
                    .apply(record, &address, &event))?,
                crate::session::ExchangeChange::Terminal(_)
            ));
        }
        let change = crate::session::tools::lsp::HostFileChange {
            reservation: Some(std::sync::Arc::new(
                crate::session::checks::MutationReservation::acquire(
                    &(workspace.path()).join("harness-state"),
                    workspace.path(),
                )?,
            )),
            scope: address.scope,
            call_id: forge_provider_api::host_tools::ToolCallId::new("rename")?,
            native_item_id: None,
            changes: Default::default(),
        };
        let database = crate::history::test::raw_connection(data.path())?;
        database.execute_batch({
            "CREATE TRIGGER refuse_file_change BEFORE INSERT ON artifact_reference
             WHEN NEW.owner_kind = 'exchange' AND NEW.role = 'host_file_change'
             BEGIN SELECT RAISE(ABORT,'file change refused'); END;"
        })?;
        let output = TurnReport {
            native: crate::session::provider::TurnMetadata {
                provider_checkpoint_id: Some("committed-checkpoint".into()),
                ..Default::default()
            },
            host_file_changes: vec![change.clone()],
            ..Default::default()
        };
        let settlement = Arc::new(SettlementCell::default());
        settlement.set_batches(vec![crate::session::provider::TurnUpdate::new(
            1,
            TurnReport {
                host_file_changes: vec![change.clone()],
                ..Default::default()
            },
        )])?;
        // Record the change in memory and release its reservation before exchange close.
        let exchange = active.record_mut();
        let actions =
            live.apply_turn_result(exchange, output, PromptMode::Chat, None, &settlement)?;
        settlement.seal_mutations(&actions.expected_mutations)?;
        assert_eq!(exchange.host_file_changes, vec![change.clone()]);
        assert_eq!(exchange.prompt.as_ptr(), original_prompt);
        assert!(
            live.store
                .load_exchange(&exchange.id)?
                .context("original exchange disappeared")?
                .host_file_changes
                .is_empty()
        );
        let _verification = crate::session::checks::CheckReservation::acquire(
            &(workspace.path()).join("harness-state"),
            workspace.path(),
            crate::workspace_lock::RepositoryAccess::Read,
        )?;
        // Settlement flushes staged host file changes atomically and surfaces SQLite failures.
        let mut closed = exchange.clone();
        closed.finish(crate::session::ExchangeOutcome::Complete, 160)?;
        let error = crate::history::test::close_exchange(&mut live.store, &closed)
            .err()
            .context("failed settlement unexpectedly acknowledged the host file change")?;
        assert!(crate::error::display_error_chain(&error).contains("file change refused"));
        assert!(
            live.store
                .load_exchange(&exchange.id)?
                .context("original exchange disappeared")?
                .host_file_changes
                .is_empty()
        );
        database.execute_batch("DROP TRIGGER refuse_file_change;")?;
        crate::history::test::close_exchange(&mut live.store, &closed)?;
        let retained = live
            .store
            .load_exchange(&exchange.id)?
            .context("recorded exchange disappeared")?;
        assert_eq!(retained.host_file_changes, vec![change]);
        assert_eq!(retained.native_checkpoint(), Some("committed-checkpoint"));
        assert_eq!(retained.state(), crate::session::ExchangeState::Complete);
        Ok(())
    }

    #[test]
    fn rejected_callback_cannot_reappear_in_a_stale_turn_report() -> Result<()> {
        let retained = crate::session::provider::TurnUpdate::new(
            1,
            TurnReport {
                plan_submit: Some(crate::session::provider::PlanSubmitRequest {
                    reason: None,
                    expected_version: 1,
                    document: Box::new(crate::plan::test_fixture("plan", "Plant herbs.")),
                    resolution_remaining: None,
                }),
                ..Default::default()
            },
        );
        let rejected = crate::session::provider::TurnUpdate::new(
            2,
            TurnReport {
                plan_submit: Some(crate::session::provider::PlanSubmitRequest {
                    reason: None,
                    expected_version: 2,
                    document: Box::new(crate::plan::test_fixture("plan", "Plant herbs.")),
                    resolution_remaining: None,
                }),
                ..Default::default()
            },
        );
        let mut snapshot = vec![retained, rejected.clone()];
        let mut output = crate::session::provider::TurnUpdate::merge_reports(&snapshot).unwrap();
        rejected.reject();
        discard_rejected_callbacks(&mut output, &mut snapshot);
        assert_eq!(output.plan_submit.as_ref().unwrap().expected_version, 1);
        assert_eq!(snapshot.len(), 1);
        assert_eq!(snapshot[0].revision, 1);
        Ok(())
    }
}
