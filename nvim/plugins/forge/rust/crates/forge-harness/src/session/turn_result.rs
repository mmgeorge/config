//! Apply provider turn results with the host effects accepted during its turn.

use super::*;
use crate::session::provider::threads::{
    TurnMutationGuard, TurnMutationId, TurnMutationKind, SettlementCell,
};

/// Retain turn metadata and the exact host actions still to settle.
pub(crate) struct PendingTurnActions {
    pub(crate) output: crate::session::provider::TurnReport,
    pub(crate) mode: PromptMode,
    pub(crate) last_batch_revision: Option<u64>,
    pub(crate) expected_mutations: Vec<TurnMutationId>,
}

impl PendingTurnActions {
    /// Find the retained batch that owns a specific terminal tool action.
    pub(super) fn mutation_id(&self, kind: TurnMutationKind) -> Option<TurnMutationId> {
        self.expected_mutations.iter().copied().find(|id| id.kind == kind)
    }

    /// Identify explicit goal control or the latest batch supplying native goal evidence.
    pub(super) fn goal_evidence_id(&self) -> Result<TurnMutationId> {
        if self.output.goal_control.is_some() {
            return self
                .mutation_id(TurnMutationKind::GoalEvidence)
                .context("goal evidence has no batch provenance");
        }
        let batch_revision = self
            .last_batch_revision
            .context("goal evidence has no batch provenance")?;
        Ok(TurnMutationId {
            batch_revision,
            kind: TurnMutationKind::GoalEvidence,
            ordinal: 0,
        })
    }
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

/// List the tool changes that still need to reach history.
fn expected_mutations(
    output: &crate::session::provider::TurnReport,
    batches: &[crate::session::provider::TurnUpdate],
    mode: PromptMode,
) -> Result<Vec<TurnMutationId>> {
    crate::error::ensure!(
        matches!(mode, PromptMode::Plan | PromptMode::PlanDiscussion)
            || output.plan_submit.is_none(),
        "plan submission is not authorized for this interaction"
    );
    let mut expected = Vec::new();
    for batch in batches {
        expected.extend(
            (0..batch.report().host_file_changes.len()).map(|ordinal| TurnMutationId {
                batch_revision: batch.revision,
                kind: TurnMutationKind::FileChange,
                ordinal,
            }),
        );
    }
    crate::error::ensure!(
        expected.len() == output.host_file_changes.len(),
        "host file effects do not match their retained batch provenance"
    );
    if output.plan_submit.is_some() {
        let batch = batches
            .iter()
            .rev()
            .find(|batch| batch.report().plan_submit.is_some())
            .context("plan submission has no batch provenance")?;
        expected.push(TurnMutationId {
            batch_revision: batch.revision,
            kind: TurnMutationKind::PlanSubmit,
            ordinal: 0,
        });
    }
    if output.goal_control.is_some() {
        let batch = batches
            .iter()
            .rev()
            .find(|batch| batch.report().goal_control.is_some())
            .context("goal control has no host effect batch")?;
        expected.push(TurnMutationId {
            batch_revision: batch.revision,
            kind: TurnMutationKind::GoalEvidence,
            ordinal: 0,
        });
    }
    Ok(expected)
}

/// Omit only terminal effects whose exact retained batch has already been published.
fn clear_published_requests(
    output: &mut crate::session::provider::TurnReport,
    batches: &[crate::session::provider::TurnUpdate],
    cell: &SettlementCell,
) -> Result<()> {
    if let Some(batch) = batches
        .iter()
        .rev()
        .find(|batch| batch.report().plan_submit.is_some())
    {
        let id = TurnMutationId {
            batch_revision: batch.revision,
            kind: TurnMutationKind::PlanSubmit,
            ordinal: 0,
        };
        if cell.mutation_published(id)? {
            output.plan_submit.take();
        }
    }
    if let Some(batch) = batches
        .iter()
        .rev()
        .find(|batch| batch.report().goal_control.is_some())
    {
        let id = TurnMutationId {
            batch_revision: batch.revision,
            kind: TurnMutationKind::GoalEvidence,
            ordinal: 0,
        };
        if cell.mutation_published(id)? {
            output.goal_control.take();
        }
    }
    Ok(())
}

impl Session {
    /// Reserve a file callback before touching the exchange.
    pub(super) fn reserve_host_file_change(
        interaction: &Exchange,
        change: &crate::session::tools::lsp::HostFileChange,
        id: TurnMutationId,
        cell: &Arc<SettlementCell>,
    ) -> Result<Option<TurnMutationGuard>> {
        use crate::session::provider::threads::MutationAdmission;
        let mut guard = match cell.reserve_mutation(id)? {
            MutationAdmission::Apply(guard) => Some(guard),
            MutationAdmission::Applied(_) => None,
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
    pub(super) fn commit_host_file_change(
        &mut self,
        change: &crate::session::tools::lsp::HostFileChange,
        guard: Option<TurnMutationGuard>,
        changed: bool,
    ) -> Result<()> {
        use crate::session::provider::threads::CommittedMutation;
        if let Some(mut guard) = guard {
            if changed {
                guard.begin_mutation();
            }
            guard.record_output(CommittedMutation {
                nodes: Vec::new(),
                events: Vec::new(),
                elicitation: None,
                awaiting_input: false,
                publication_drained: true,
                plan_document: None,
                plan_record: None,
            })?;
        }
        self.observe_host_edit(change);
        change.recorded()?;
        Ok(())
    }

    /// Apply turn metadata and file effects, then retain the IDs of expected host actions.
    pub(crate) fn apply_turn_result(
        &mut self,
        interaction: &mut Exchange,
        mut output: crate::session::provider::TurnReport,
        mut mode: PromptMode,
        task: Option<&crate::session::tasks::TaskPermit>,
        settlement: &Arc<SettlementCell>,
    ) -> Result<Box<PendingTurnActions>> {
        let mut batches = settlement.batches()?;
        discard_rejected_callbacks(&mut output, &mut batches);
        if matches!(mode, PromptMode::Plan | PromptMode::PlanDiscussion)
            && let Some(permit) = task
            && permit.validate(self.tasks.current()?.as_ref()).is_err()
        {
            output.plan_submit = None;
            output.control_error = None;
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

        if let Some(control_error) = output.control_error.take() {
            crate::error::bail!(control_error);
        }

        clear_published_requests(&mut output, &batches, settlement)?;
        let expected_mutations = expected_mutations(&output, &batches, mode)?;
        Ok(Box::new(PendingTurnActions {
            output,
            mode,
            last_batch_revision: batches.last().map(|batch| batch.revision),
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
        let mut exchange = live
            .test_open_exchange(text, 100)
            .await?;
        let address =
            crate::history::test::allocate_fixture_turn(&live.store, &exchange, 100)?;
        let scope = address.scope.clone();
        let event = crate::session::provider::ProviderEvent::Turn {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            event: crate::session::provider::TurnEvent::Started(
                forge_provider_api::turn::TurnStarted::new(100),
            ),
        };
        {
            let start = crate::session::fixture::start(&mut exchange, &scope.into(), &event)?
                .context("fixture turn did not start")?;
            assert!(
                live
                    .store
                    .stage_root_native_turn_start(&mut exchange, &start, &[], None, None)?
                    .0
            );
        }
        Ok((exchange, address))
    }

    /// Keep mutation exclusion after a failed save and acknowledge only the successful retry.
    #[tokio::test]
    async fn failed_file_change_save_retains_reservation_and_unsaved_state() -> Result<()> {
        let workspace = super::super::test::repository();
        let data = tempfile::tempdir()?;
        let mut live = super::super::test::fixture_state(workspace.path(), data.path());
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
            let observation = crate::session::provider::test_support::native_event(
                address.scope.clone(),
                crate::session::provider::ProviderEvent::Turn {
                    thread_id: address.thread_id.clone(),
                    turn_id: address.turn_id.clone(),
                    event: crate::session::provider::TurnEvent::Completed(completed),
                },
            );
            let timeline = std::sync::Arc::clone(&live.observer.timeline);
            let context = live.exchange_event_context(
                active.record(), &observation, None, &[], None,
            )?;
            let mut timeline = timeline.lock().unwrap();
            assert!(matches!(
                active.update(&mut timeline, |record| context.apply(record, &address, &observation))?,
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
            call_id: forge_provider_api::control::ToolCallId::new("rename")?,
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
            live
                .store
                .load_exchange(&exchange.id)?
                .context("original exchange disappeared")?
                .host_file_changes
                .is_empty()
        );
        let _verification = crate::session::checks::CheckReservation::acquire(
            &(workspace.path()).join("harness-state"),
            workspace.path(),
            crate::session::checks::CheckPurpose::Verify,
        )?;
        // Settlement flushes staged host file changes atomically and surfaces SQLite failures.
        let error = exchange
            .commit_finish(crate::session::ExchangeOutcome::Complete, 160, |settled| {
                live.store.save_exchange_close(settled, &[])
            })
            .err()
            .context("failed settlement unexpectedly acknowledged the host file change")?;
        assert!(crate::error::display_error_chain(&error).contains("file change refused"));
        assert!(!exchange.is_finished());
        assert!(
            live
                .store
                .load_exchange(&exchange.id)?
                .context("original exchange disappeared")?
                .host_file_changes
                .is_empty()
        );
        database.execute_batch("DROP TRIGGER refuse_file_change;")?;
        exchange.commit_finish(crate::session::ExchangeOutcome::Complete, 160, |settled| {
            live.store.save_exchange_close(settled, &[])
        })?;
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
                    plan_id: "plan".into(),
                    expected_version: 1,
                    authoring_snapshot: None,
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
                    plan_id: "plan".into(),
                    expected_version: 2,
                    authoring_snapshot: None,
                    resolution_remaining: None,
                }),
                ..Default::default()
            },
        );
        let mut snapshot = vec![retained, rejected.clone()];
        let mut output =
            crate::session::provider::TurnUpdate::merge_reports(&snapshot).unwrap();
        rejected.reject();
        discard_rejected_callbacks(&mut output, &mut snapshot);
        assert_eq!(output.plan_submit.as_ref().unwrap().expected_version, 1);
        let expected = expected_mutations(&output, &snapshot, PromptMode::Plan)?;
        assert_eq!(expected.len(), 1);
        assert_eq!(expected[0].batch_revision, 1);
        assert_eq!(
            expected[0].kind,
            crate::session::provider::threads::TurnMutationKind::PlanSubmit
        );
        Ok(())
    }
}
