use super::*;

/// Retain the host request and its settlement authority until acknowledgment.
pub(crate) struct ForegroundFinalization {
    pub(crate) submission: Option<PromptSubmission>,
    pub(crate) mode: PromptMode,
    pub(crate) events: Vec<SessionEvent>,
    pub(crate) outcome: Result<ProviderCompletion, ProviderError>,
    pub(crate) settlement: Arc<crate::provider::session_execution::SettlementCell>,
    question_override: Option<ProviderCompletion>,
    pub(crate) staged: Option<Box<interaction::StagedHostCompletion>>,
    pub(crate) plan_mutations: Option<foreground_plan_effect::PlanMutationQueue>,
    plan_current: Option<PlanRecord>,
    plan_submission_id: Option<crate::provider::session_execution::HostEffectId>,
    pub(crate) plan_submission_publication_pending: bool,
    nonplan_question_terminal: bool,
    goal_terminal_pending: bool,
    goal_continuing: bool,
    goal_request_rejected: bool,
    phase_checkpoint: Option<Result<Box<execution::ReservedWorkspace>>>,
    pub(crate) goal_waiting_questions: bool,
    checks: Option<check_admission::AutomaticCheckTransaction>,
    closing_checkpoint: Option<checkpoint_settlement::FinalCheckpointResult>,
    closing_outcome: Option<crate::exchange::ExchangeOutcome>,
    waiting_for_check_results: bool,
    checkpoint_needs_refresh: bool,
    check_result: Option<(Value, Vec<SessionEvent>)>,
    auto_compaction_job: Option<compaction::CompactionJob>,
    pub(crate) prepared_response: Option<Response>,
    pub(crate) pending_check_action: Option<check_admission::AutomaticCheckAction>,
    check_continuation_requested: bool,
    pub(crate) clarification_request: Option<ProviderRequest>,
    repair_request: Option<ProviderRequest>,
    repair_active: bool,
    exchange_event_published: bool,
    exchange_event_staged: bool,
    admission_postprocessed: bool,
    planning_observed_turn: Option<crate::task::TaskTurnId>,
    needs_host_revalidation: bool,
    pending_stale_continuation: Option<(
        ProviderRequest,
        Option<crate::provider::SteerCommand>,
        crate::provider::retry::RetryState,
    )>,
    phase: FinalizationPhase,
    collection: Option<ForegroundCollection>,
}

#[derive(Clone, Copy, Eq, PartialEq, serde::Serialize)]
#[serde(rename_all = "snake_case")]
pub(super) enum FinalizationPhase {
    Effects,
    EffectsRequested,
    AwaitingPublication,
    InitialCheckpoint,
    Checkpoint,
    Checks,
    ChecksRequested,
    ClarificationPublication,
    CheckRepairPublication,
    CheckDiagnostic,
    AutoCompactionStart,
    AutoCompactionRunning,
    AutoCompactionEnd,
    FinalPublication,
    FinalDrain,
    SettlementCheckpoint,
    Commit,
    RefreshSettlement,
    ResumeStale,
    WaitingStaleQuestion,
    Complete,
}

impl ForegroundFinalization {
    /// Identify the finalization step currently waiting for a signal.
    pub(super) fn phase(&self) -> FinalizationPhase {
        self.phase
    }

    /// Capture a collection transition authorized by the exchange owner before reading native termination.
    pub(crate) fn set_collection(&mut self, disposition: ForegroundCollection) {
        self.collection = Some(disposition);
        if self.phase == FinalizationPhase::WaitingStaleQuestion {
            self.phase = FinalizationPhase::ResumeStale;
            self.check_continuation_requested = false;
        }
    }

    /// Reuse this host envelope for an admitted same-invocation follow-up.
    pub(crate) fn resume_native(
        &mut self,
        outcome: ProviderCompletion,
        question_override: Option<ProviderCompletion>,
    ) -> Result<()> {
        self.resume(Ok(outcome), question_override)
    }

    /// Settle a cancelled same-invocation follow-up through the envelope that already owns the
    /// prompt submission. The original turn transferred that authority when it first finalized,
    /// so a cancelled clarification, check-repair, or retry turn cannot take it again.
    pub(crate) fn resume_stopped(&mut self, reason: ProviderError) -> Result<()> {
        self.resume(Err(reason), None)
    }

    fn resume(
        &mut self,
        outcome: Result<ProviderCompletion, ProviderError>,
        question_override: Option<ProviderCompletion>,
    ) -> Result<()> {
        anyhow::ensure!(
            matches!(
                self.phase,
                FinalizationPhase::ClarificationPublication
                    | FinalizationPhase::CheckRepairPublication
                    | FinalizationPhase::ResumeStale
            ),
            "host continuation is not active"
        );
        self.outcome = outcome;
        self.question_override = question_override;
        self.staged = None;
        self.plan_mutations = None;
        self.plan_current = None;
        self.plan_submission_id = None;
        self.plan_submission_publication_pending = false;
        self.nonplan_question_terminal = false;
        self.goal_request_rejected = false;
        self.closing_checkpoint = None;
        self.closing_outcome = None;
        self.checkpoint_needs_refresh = false;
        self.phase = FinalizationPhase::Effects;
        Ok(())
    }
    pub(crate) fn take_effect_request(&mut self) -> bool {
        if self.phase != FinalizationPhase::Effects {
            return false;
        }
        self.phase = FinalizationPhase::EffectsRequested;
        true
    }
    pub(crate) fn take_check_request(&mut self) -> bool {
        if self.phase != FinalizationPhase::Checks {
            return false;
        }
        self.phase = FinalizationPhase::ChecksRequested;
        true
    }
    pub(crate) fn take_check_continuation_request(&mut self) -> bool {
        if self.phase == FinalizationPhase::ResumeStale && !self.check_continuation_requested {
            self.check_continuation_requested = true;
            return true;
        }
        if self.pending_check_action.is_none() || self.check_continuation_requested {
            return false;
        }
        self.check_continuation_requested = true;
        true
    }

    /// Wait until the service has drained every publication and outstanding effect job.
    pub(crate) fn effects_applied(&mut self) -> Result<ForegroundAction> {
        anyhow::ensure!(
            self.phase == FinalizationPhase::EffectsRequested,
            "host effects are not pending"
        );
        self.phase = FinalizationPhase::AwaitingPublication;
        Ok(ForegroundAction::WaitForPublicationDrain)
    }
    /// Create a heap-owned envelope retained across host settlement phases.
    pub(crate) fn new(
        submission: PromptSubmission,
        mode: PromptMode,
        events: Vec<SessionEvent>,
        outcome: Result<ProviderCompletion, ProviderError>,
        settlement: Arc<crate::provider::session_execution::SettlementCell>,
        question_override: Option<ProviderCompletion>,
        collection: Option<ForegroundCollection>,
    ) -> Box<Self> {
        Box::new(Self {
            submission: Some(submission),
            mode,
            events,
            outcome,
            settlement,
            question_override,
            staged: None,
            plan_mutations: None,
            plan_current: None,
            plan_submission_id: None,
            plan_submission_publication_pending: false,
            nonplan_question_terminal: false,
            goal_terminal_pending: false,
            goal_continuing: false,
            goal_request_rejected: false,
            phase_checkpoint: None,
            goal_waiting_questions: false,
            checks: None,
            closing_checkpoint: None,
            closing_outcome: None,
            waiting_for_check_results: false,
            checkpoint_needs_refresh: false,
            check_result: None,
            auto_compaction_job: None,
            prepared_response: None,
            pending_check_action: None,
            check_continuation_requested: false,
            clarification_request: None,
            repair_request: None,
            repair_active: false,
            exchange_event_published: false,
            exchange_event_staged: false,
            admission_postprocessed: false,
            planning_observed_turn: None,
            needs_host_revalidation: false,
            pending_stale_continuation: None,
            phase: FinalizationPhase::Effects,
            collection,
        })
    }

    /// Advance only after the effects have been applied and their presentation delivered.
    pub(crate) fn effects_delivered(
        &mut self,
        broker: &mut HarnessBroker,
        runtime: &mut ExchangeRuntime,
        exchange: &mut Exchange,
        outcome: crate::exchange::ExchangeOutcome,
    ) -> Result<ForegroundAction> {
        anyhow::ensure!(
            self.phase == FinalizationPhase::AwaitingPublication,
            "host publication is not pending"
        );
        self.settlement.validate_effects_settled()?;
        if outcome == crate::exchange::ExchangeOutcome::Cancelled
            && self.collection == Some(ForegroundCollection::Restart)
        {
            if runtime.checkpoint.is_some() {
                self.phase = FinalizationPhase::InitialCheckpoint;
                return Ok(ForegroundAction::Wait);
            }
            return self.settle_collected_restart(broker, exchange);
        }
        if outcome == crate::exchange::ExchangeOutcome::Cancelled {
            if matches!(self.collection, Some(ForegroundCollection::Cancel(_))) {
                broker.interrupt_chat_questions(&exchange.id)?;
            } else {
                broker.retire_stopped_questions(Some(&exchange.id))?;
            }
        } else if outcome == crate::exchange::ExchangeOutcome::Complete
            && broker
                .questions
                .snapshot()?
                .required_pending_in_exchange(&exchange.id)
        {
            // Steering can end a native question tool without resolving its durable decision.
            exchange.set_awaiting_input(true);
            if broker.store.uses_event_history() {
                let patch = broker.present_clock_stop(exchange)?;
                if !patch.is_empty() {
                    self.events
                        .push(broker.event("document_changed", patch.notification())?);
                }
            } else {
                exchange.pause(broker.clock.now_ms());
                broker.store.save_exchange(exchange)?;
            }
        }
        if exchange.awaiting_input() && outcome != crate::exchange::ExchangeOutcome::Cancelled {
            self.phase = FinalizationPhase::Checks;
            return Ok(ForegroundAction::Wait);
        }
        if exchange.state() == ExchangeState::Running
            && outcome != crate::exchange::ExchangeOutcome::Cancelled
            && !broker
                .check_runner
                .pending_exchange_checks(&broker.store, exchange)?
                .is_empty()
        {
            // Release this native turn while the same exchange still owns check delivery.
            let patch = broker.present_clock_stop(exchange)?;
            if !patch.is_empty() {
                self.events
                    .push(broker.event("document_changed", patch.notification())?);
            }
            self.waiting_for_check_results = true;
            self.phase = FinalizationPhase::Checks;
            return Ok(ForegroundAction::Wait);
        }
        anyhow::ensure!(
            runtime.exchange_id == exchange.id,
            "checkpoint runtime crosses exchange ownership"
        );
        let event_history = broker.store.uses_event_history();
        if event_history {
            self.closing_outcome = Some(outcome);
        }
        // A cancelled continuation can change the final outcome without replacing the
        // original finalization event that authorized the repair.
        if !event_history
            || exchange.state() != ExchangeState::Finalizing
            || !matches!(
                outcome,
                crate::exchange::ExchangeOutcome::Cancelled
                    | crate::exchange::ExchangeOutcome::Interrupted
            )
        {
            broker.persist_finalization_entry(exchange, outcome, broker.clock.now_ms())?;
        }
        if outcome == crate::exchange::ExchangeOutcome::Cancelled && runtime.tools_blocked() {
            runtime
                .tool_gate
                .as_ref()
                .context("blocked checkpoint gate is missing")?
                .complete(Err(crate::checkpoint::CheckpointGateError::OwnerEnded));
            runtime.checkpoint.take();
            exchange.finalization_error = None;
            if !broker.store.uses_event_history() {
                exchange.finish(outcome, broker.clock.now_ms())?;
                broker.store.save_exchange(exchange)?;
            }
            self.phase = FinalizationPhase::Checks;
            return Ok(ForegroundAction::Wait);
        }
        if runtime.checkpoint.is_some() {
            self.phase = FinalizationPhase::InitialCheckpoint;
            return Ok(ForegroundAction::Wait);
        }
        self.prepare_checkpoint(broker, exchange)
    }

    /// Commit the completed initial barrier before starting final capture.
    pub(crate) fn initial_checkpoint_completed(
        &mut self,
        broker: &mut HarnessBroker,
        runtime: &mut ExchangeRuntime,
        exchange: &mut Exchange,
        result: Result<crate::checkpoint::CheckpointRecord>,
    ) -> Result<ForegroundAction> {
        // Baseline capture races native completion and host publication. Consume its
        // result immediately even when finalization has not reached its waiting phase.
        let waiting = self.phase == FinalizationPhase::InitialCheckpoint;
        broker.finish_initial_checkpoint(runtime, exchange, result)?;
        if !waiting {
            return Ok(ForegroundAction::Wait);
        }
        if matches!(self.outcome, Err(ProviderError::Cancelled))
            && self.collection == Some(ForegroundCollection::Restart)
        {
            return self.settle_collected_restart(broker, exchange);
        }
        self.prepare_checkpoint(broker, exchange)
    }

    /// Keep the original checkpoint and exchange open for the configuration continuation.
    fn settle_collected_restart(
        &mut self,
        broker: &mut HarnessBroker,
        exchange: &mut Exchange,
    ) -> Result<ForegroundAction> {
        let now_ms = broker.clock.now_ms();
        let previous_clock = exchange.clock;
        exchange.pause_for_restart(now_ms)?;
        if broker.store.uses_event_history() {
            broker
                .store
                .save_event_restart_pause(exchange, previous_clock, now_ms)?;
        } else {
            broker.store.save_exchange(exchange)?;
        }
        broker.save_session()?;
        self.phase = FinalizationPhase::Checks;
        Ok(ForegroundAction::Wait)
    }

    fn prepare_checkpoint(
        &mut self,
        broker: &mut HarnessBroker,
        exchange: &mut Exchange,
    ) -> Result<ForegroundAction> {
        let outcome = exchange
            .finalization_outcome()
            .context("exchange has no finalization outcome")?;
        if broker.checkpoint.is_none() {
            broker
                .store
                .require_settled_descendants(exchange)
                .context("exchange finalization requires settled child work")?;
            let mut changes = crate::exchange::ProviderDiffBuilder::default();
            broker.visit_provider_exchanges(exchange, |item| changes.record(item))?;
            exchange.attributed_diff_text = changes.finish();
            exchange.attributed_matches_checkpoint = false;
            if !broker.store.uses_event_history() {
                broker.close_foreground_without_checkpoint(exchange, outcome, &mut self.events)?;
            }
            self.phase = FinalizationPhase::Checks;
            return Ok(ForegroundAction::Wait);
        }
        let job = broker.prepare_final_checkpoint(exchange, outcome)?;
        self.phase = FinalizationPhase::Checkpoint;
        Ok(ForegroundAction::Effect(ForegroundJob::FinalCheckpoint(
            Box::new(job),
        )))
    }

    pub(crate) fn checkpoint_completed(
        &mut self,
        broker: &mut HarnessBroker,
        exchange: &mut Exchange,
        result: Result<checkpoint_settlement::FinalCheckpointResult>,
    ) -> Result<ForegroundAction> {
        anyhow::ensure!(
            matches!(
                self.phase,
                FinalizationPhase::Checkpoint | FinalizationPhase::SettlementCheckpoint
            ),
            "unexpected final checkpoint"
        );
        if broker.store.uses_event_history() {
            if let Some(captured) = broker.stage_final_checkpoint(exchange, result?)? {
                self.closing_checkpoint = Some(captured);
                self.phase = if self.phase == FinalizationPhase::SettlementCheckpoint {
                    FinalizationPhase::FinalDrain
                } else {
                    FinalizationPhase::Checks
                };
                return Ok(ForegroundAction::Wait);
            }
            let outcome = exchange
                .finalization_outcome()
                .context("exchange has no finalization outcome")?;
            return Ok(ForegroundAction::Effect(ForegroundJob::FinalCheckpoint(
                Box::new(broker.prepare_final_checkpoint(exchange, outcome)?),
            )));
        }
        let captured = result?;
        let outcome = exchange
            .finalization_outcome()
            .context("exchange has no finalization outcome")?;
        match broker.commit_final_checkpoint_as(
            exchange,
            captured,
            outcome,
            Some(&mut self.events),
        )? {
            checkpoint_settlement::FinalCheckpointCommit::Stale => {
                let outcome = exchange
                    .finalization_outcome()
                    .context("exchange has no finalization outcome")?;
                Ok(ForegroundAction::Effect(ForegroundJob::FinalCheckpoint(
                    Box::new(broker.prepare_final_checkpoint(exchange, outcome)?),
                )))
            }
            checkpoint_settlement::FinalCheckpointCommit::Committed(_) => {
                self.phase = FinalizationPhase::Checks;
                Ok(ForegroundAction::Wait)
            }
        }
    }

    /// Advance after the automatic-check transaction and its publication finish.
    pub(crate) fn checks_delivered(&mut self) -> Result<ForegroundAction> {
        anyhow::ensure!(
            self.phase == FinalizationPhase::FinalDrain,
            "final publication has not drained"
        );
        self.commit()
    }
    fn commit(&mut self) -> Result<ForegroundAction> {
        self.settlement.validate_effects_settled()?;
        anyhow::ensure!(
            self.prepared_response.is_some(),
            "foreground response was not prepared before settlement"
        );
        self.phase = FinalizationPhase::Commit;
        Ok(ForegroundAction::Effect(ForegroundJob::SettlementCommit {
            cell: self.settlement.clone(),
            requirement: SettlementRequirement::Native,
            undispatched: Vec::new(),
        }))
    }

    pub(crate) fn settlement_committed(
        &mut self,
        engine: Arc<crate::provider::session_execution::SessionExecution>,
        scope: crate::provider::InvocationScope,
        result: Result<(), crate::provider::session_execution::SettlementError>,
    ) -> Result<ForegroundAction> {
        use crate::provider::session_execution::SettlementError;
        anyhow::ensure!(
            self.phase == FinalizationPhase::Commit,
            "unexpected settlement acknowledgment"
        );
        match result {
            Ok(()) => {
                self.phase = FinalizationPhase::Complete;
                Ok(ForegroundAction::Wait)
            }
            Err(SettlementError::Stale) => {
                let checkout = self.settlement.checkout()?;
                self.phase = FinalizationPhase::RefreshSettlement;
                Ok(ForegroundAction::Effect(ForegroundJob::SettlementRefresh {
                    engine,
                    scope,
                    checkout,
                }))
            }
            Err(error) => Err(error.into()),
        }
    }

    pub(crate) fn is_complete(&self) -> bool {
        self.phase == FinalizationPhase::Complete
    }

    /// Restore the newer ticket before rerunning host effects and prerequisites.
    pub(crate) fn settlement_refreshed(
        &mut self,
        mut checkout: crate::provider::session_execution::SettlementCheckout,
        ready: Result<crate::provider::session_execution::NativeReady, ProviderError>,
    ) -> Result<()> {
        anyhow::ensure!(
            self.phase == FinalizationPhase::RefreshSettlement,
            "unexpected settlement readiness"
        );
        let ready = ready?;
        checkout.replace(ready.ticket);
        self.settlement.set_batches(ready.batches)?;
        let provenance = self
            .staged
            .as_ref()
            .map(|staged| &staged.output)
            .or_else(|| self.outcome.as_ref().ok());
        let mut outcome = match (ready.outcome, &self.question_override) {
            (Ok(mut output), Some(override_output)) => {
                output.merge_native(override_output.native.clone());
                Ok(output)
            }
            (Err(ProviderError::Cancelled), Some(override_output)) => {
                let mut output = override_output.clone();
                let native = output.native.clone();
                for batch in self.settlement.batches()? {
                    output.merge_execution(batch.completion);
                }
                output.merge_native(native);
                Ok(output)
            }
            (outcome, _) => outcome,
        };
        if let (Some(previous), Ok(current)) = (provenance, &mut outcome) {
            current.dispatched_task_permit = previous.dispatched_task_permit.clone();
            current.dispatched_execution_id = previous.dispatched_execution_id.clone();
            current.dispatched_entry_id = previous.dispatched_entry_id.clone();
        }
        self.outcome = outcome;
        self.staged = None;
        self.plan_mutations = None;
        self.plan_current = None;
        self.plan_submission_id = None;
        self.plan_submission_publication_pending = false;
        self.nonplan_question_terminal = false;
        self.goal_terminal_pending = false;
        self.goal_continuing = false;
        self.goal_waiting_questions = false;
        self.checks = None;
        self.closing_checkpoint = None;
        self.closing_outcome = None;
        self.waiting_for_check_results = false;
        self.checkpoint_needs_refresh = false;
        self.check_result = None;
        self.auto_compaction_job = None;
        self.prepared_response = None;
        self.pending_check_action = None;
        self.check_continuation_requested = false;
        self.needs_host_revalidation = true;
        self.phase = FinalizationPhase::Effects;
        Ok(())
    }
}

impl HarnessBroker {
    /// Preserve a definite failed native result independently from its recorded terminal intent.
    pub(super) fn reject_terminal_requests(
        &mut self,
        transaction: &ForegroundTransaction,
        reason: &str,
    ) -> Result<()> {
        if let Some(pending) = &transaction.pending_execution_phase {
            self.store
                .reject_terminal_request(&self.session.id, pending.request_id(), reason)?;
        }
        for batch in transaction.settlement.batches()? {
            if let Some(control) = &batch.completion.goal_control {
                self.store.reject_terminal_request(
                    &self.session.id,
                    &control.request_id,
                    reason,
                )?;
            }
        }
        Ok(())
    }

    /// Seal the planning invocation without requesting native interruption.
    pub(crate) fn seal_plan_acceptance(
        &self,
        dispatch: &TurnTransaction,
        record: impl FnOnce(crate::timeline::TimelineOwner) -> Result<()>,
    ) -> Result<(String, Option<String>)> {
        let transaction = match dispatch {
            TurnTransaction::Running { transaction, .. }
            | TurnTransaction::Finalizing { transaction, .. } => transaction,
            _ => anyhow::bail!("plan acceptance has no active planning invocation"),
        };
        anyhow::ensure!(
            matches!(
                transaction.mode,
                PromptMode::Plan | PromptMode::PlanDiscussion
            ),
            "execution approval cannot advance a non-planning invocation"
        );
        transaction
            .task_authority
            .as_ref()
            .context("planning authority is missing")?
            .seal_mutations(|| {
                record(crate::timeline::TimelineOwner::exchange(
                    &transaction.state.interaction,
                ))
            })?;
        Ok((
            transaction.state.interaction.id.clone(),
            transaction
                .state
                .interaction
                .turn
                .last()
                .map(|turn| turn.id().to_owned()),
        ))
    }

    pub(crate) fn stale_continuation_waits_for_question(&self, dispatch: &TurnTransaction) -> bool {
        matches!(dispatch, TurnTransaction::Finalizing { transaction, .. }
            if transaction.finalization.as_ref().is_some_and(|finalization| finalization.phase == FinalizationPhase::WaitingStaleQuestion))
    }

    pub(crate) fn resume_stale_after_question(
        &mut self,
        dispatch: &mut TurnTransaction,
    ) -> Result<ForegroundAction> {
        let TurnTransaction::Finalizing { transaction, .. } = dispatch else {
            anyhow::bail!("stale continuation question has no finalizing owner");
        };
        if self
            .questions
            .snapshot()?
            .required_in_exchange(&transaction.state.interaction.id)
        {
            return Ok(ForegroundAction::Wait);
        }
        transaction.state.interaction = self
            .store
            .load_exchange(&transaction.state.interaction.id)?
            .context("stale continuation exchange disappeared")?;
        let finalization = transaction
            .finalization
            .as_mut()
            .context("finalization is missing")?;
        finalization.needs_host_revalidation = true;
        finalization.phase = FinalizationPhase::Effects;
        Ok(ForegroundAction::Wait)
    }

    /// Refresh host prerequisites before re-admitting a proven unsent continuation.
    pub(crate) fn refresh_stale_continuation(
        &mut self,
        dispatch: &mut TurnTransaction,
        request: ProviderRequest,
        command: Option<crate::provider::SteerCommand>,
        retry: crate::provider::retry::RetryState,
    ) -> Result<ForegroundAction> {
        let TurnTransaction::Running {
            transaction,
            admission,
        } = dispatch
        else {
            anyhow::bail!("stale continuation has no running owner");
        };
        anyhow::ensure!(
            transaction
                .finalization
                .as_ref()
                .is_none_or(|finalization| finalization.pending_stale_continuation.is_none()),
            "another stale continuation is retained"
        );
        let checkout = transaction.settlement.checkout()?;
        let ticket = checkout
            .ticket()
            .context("stale continuation has no settlement ticket")?;
        if transaction.finalization.is_none() {
            let submission = admission.take_submission()?;
            let events = std::mem::take(&mut admission.events);
            let provenance = ProviderCompletion {
                dispatched_task_permit: transaction.dispatched_task_permit.clone(),
                dispatched_execution_id: transaction.dispatched_execution_id.clone(),
                dispatched_entry_id: transaction.dispatched_entry_id.clone(),
                ..Default::default()
            };
            transaction.finalization = Some(ForegroundFinalization::new(
                submission,
                transaction.mode,
                events,
                Ok(provenance),
                transaction.settlement.clone(),
                None,
                transaction.collection,
            ));
        }
        let finalization = transaction
            .finalization
            .as_mut()
            .context("finalization was not initialized")?;
        finalization.pending_stale_continuation = Some((request, command, retry));
        finalization.phase = FinalizationPhase::RefreshSettlement;
        ticket.retire_for_refresh();
        let engine = transaction.engine.clone();
        let scope = transaction.state.scope.clone();
        let old = std::mem::replace(dispatch, TurnTransaction::Transitioning);
        let TurnTransaction::Running {
            transaction,
            admission,
        } = old
        else {
            unreachable!("running owner checked above")
        };
        *dispatch = TurnTransaction::Finalizing {
            transaction,
            admission,
        };
        Ok(ForegroundAction::Effect(ForegroundJob::SettlementRefresh {
            engine,
            scope,
            checkout,
        }))
    }

    /// Apply one owned checkpoint or settlement result to the retained finalization.
    pub(crate) fn step_foreground_finalization(
        &mut self,
        dispatch: &mut super::foreground_dispatch::TurnTransaction,
        signal: ForegroundSignal,
    ) -> Result<ForegroundAction> {
        let super::foreground_dispatch::TurnTransaction::Finalizing {
            transaction,
            admission,
        } = dispatch
        else {
            anyhow::bail!("foreground dispatch is not finalizing");
        };
        let finalization = transaction
            .finalization
            .as_mut()
            .context("finalization envelope is missing")?;
        match signal {
            ForegroundSignal::TerminalWorkspaceCompleted(result) => {
                finalization.phase_checkpoint = Some(result);
                self.prepare_foreground_host_effects(transaction, admission)
            }
            ForegroundSignal::FinalizeEffectsRequested => {
                self.prepare_foreground_host_effects(transaction, admission)
            }
            ForegroundSignal::PlanMutationCompleted(result) => {
                let queue = finalization
                    .plan_mutations
                    .as_mut()
                    .context("plan mutation queue is missing")?;
                queue.complete(self, result)?;
                if let Some(staged) = finalization.staged.as_mut() {
                    staged.output.dispatched_task_permit = Some(queue.permit().clone());
                }
                if let Some(job) = queue.next_job(self)? {
                    Ok(ForegroundAction::Effect(ForegroundJob::PlanMutation(
                        Box::new(job),
                    )))
                } else {
                    finalization.plan_current = Some(queue.plan().clone());
                    if let Some(action) = self.schedule_plan_submission(finalization)? {
                        return Ok(action);
                    }
                    if let Some(action) = self.schedule_plan_question(finalization)? {
                        return Ok(action);
                    }
                    if let Some(action) = self
                        .apply_nonplan_question(finalization, &mut transaction.state.interaction)?
                    {
                        return Ok(action);
                    }
                    self.schedule_remaining_host_effects(
                        finalization,
                        &transaction.state.interaction,
                    )
                }
            }
            ForegroundSignal::PlanQuestionCompleted(result) => {
                let id = finalization
                    .plan_submission_id
                    .context("plan question receipt is missing")?;
                let staged = finalization
                    .staged
                    .as_mut()
                    .context("host completion is missing")?;
                let permit = staged
                    .output
                    .dispatched_task_permit
                    .as_ref()
                    .context("plan question task authority is missing")?;
                let plan = finalization
                    .plan_current
                    .as_mut()
                    .context("plan question owner is missing")?;
                let events = self.commit_plan_question(
                    &mut transaction.state.interaction,
                    plan,
                    permit,
                    staged.output.dispatched_entry_id.as_ref(),
                    result?,
                )?;
                let current = self
                    .task_controller
                    .current()?
                    .context("planning task disappeared")?;
                permit.validate_observation(Some(&current))?;
                staged.output.dispatched_task_permit = Some(current.permit());
                if finalization
                    .settlement
                    .pending_effect_publications()?
                    .contains(&id)
                {
                    let mut delivery =
                        self.prepare_provider_delivery(AppliedProviderEvent::None)?;
                    delivery.events = events;
                    finalization.plan_submission_publication_pending = true;
                    return Ok(ForegroundAction::Effect(
                        ForegroundJob::PlanTerminalPublication {
                            delivery,
                            cell: finalization.settlement.clone(),
                            id,
                        },
                    ));
                }
                self.finish_plan_terminal_effects(finalization)
            }
            ForegroundSignal::PlanSubmissionCompleted(result) => {
                let id = finalization
                    .plan_submission_id
                    .context("plan submission receipt is missing")?;
                let staged = finalization
                    .staged
                    .as_mut()
                    .context("host completion is missing")?;
                let permit = staged
                    .output
                    .dispatched_task_permit
                    .as_ref()
                    .context("plan submission task authority is missing")?;
                let plan = finalization
                    .plan_current
                    .as_mut()
                    .context("plan submission owner is missing")?;
                let submission = self.commit_plan_submission(
                    &mut transaction.state.interaction,
                    &transaction.state.scope,
                    plan,
                    permit,
                    staged.output.dispatched_entry_id.as_ref(),
                    result?,
                )?;
                let current = self
                    .task_controller
                    .current()?
                    .context("planning task disappeared")?;
                permit.validate_observation(Some(&current))?;
                staged.output.dispatched_task_permit = Some(current.permit());
                if finalization
                    .settlement
                    .pending_effect_publications()?
                    .contains(&id)
                {
                    let mut delivery =
                        self.prepare_provider_delivery(AppliedProviderEvent::None)?;
                    delivery.events = submission.events;
                    finalization.plan_submission_publication_pending = true;
                    return Ok(ForegroundAction::Effect(
                        ForegroundJob::PlanTerminalPublication {
                            delivery,
                            cell: finalization.settlement.clone(),
                            id,
                        },
                    ));
                }
                self.finish_plan_terminal_effects(finalization)
            }
            ForegroundSignal::PlanTerminalPublished(result) => {
                anyhow::ensure!(
                    finalization.plan_submission_publication_pending,
                    "plan submission publication was not pending"
                );
                admission.events.extend(result?);
                finalization.plan_submission_publication_pending = false;
                if finalization.goal_terminal_pending {
                    finalization.goal_terminal_pending = false;
                    self.finish_goal_effects(finalization)
                } else if finalization.nonplan_question_terminal {
                    self.finish_nonplan_question_effects(
                        finalization,
                        &transaction.state.interaction,
                    )
                } else {
                    self.finish_plan_terminal_effects(finalization)
                }
            }
            ForegroundSignal::GoalProgressCompleted(result) => self.commit_owned_goal_progress(
                finalization,
                &transaction.state.interaction,
                (*result)?,
            ),
            ForegroundSignal::ExecutionProgressCompleted(result) => {
                let foreground_goal_effect::ExecutionProgressResult {
                    progress,
                    permit,
                    guard,
                } = (*result)?;
                self.commit_owned_execution_evidence(
                    finalization,
                    &transaction.state.interaction,
                    permit,
                    guard,
                    Some(progress),
                )
            }
            ForegroundSignal::PublicationDrained => {
                self.complete_foreground_publication(transaction, admission)
            }
            ForegroundSignal::ClarificationPublished(result) => {
                anyhow::ensure!(
                    finalization.phase == FinalizationPhase::ClarificationPublication,
                    "clarification publication was not pending"
                );
                admission.events.extend(result?);
                if finalization.collection.is_some() {
                    finalization.clarification_request = None;
                    admission.clarification = None;
                    finalization.resume_stopped(ProviderError::Cancelled)?;
                    return Ok(ForegroundAction::Wait);
                }
                let request = finalization
                    .clarification_request
                    .take()
                    .context("clarification request is missing")?;
                admission.clarification = None;
                let task = self
                    .task_controller
                    .current()?
                    .filter(|task| task.entry_accepted());
                transaction.dispatched_task_permit = task.as_ref().map(|task| task.permit());
                transaction.dispatched_execution_id =
                    task.as_ref().and_then(|task| match &task.workflow {
                        crate::task::WorkflowSnapshot::Implement { execution } => {
                            Some(execution.record.id.clone())
                        }
                        _ => None,
                    });
                transaction.dispatched_entry_id = task
                    .as_ref()
                    .and_then(|task| task.entry.as_ref())
                    .map(|entry| entry.id.clone());
                transaction.mode = request.mode;
                transaction.request = request.clone();
                let submission = ProviderSubmission {
                    request,
                    engine: transaction.engine.clone(),
                    sink: transaction.provider_event_sink.clone(),
                    trace: self.trace.clone(),
                    store: self.submission_store.clone(),
                    continuation: None,
                    settlement: transaction.settlement.clone(),
                    retry: Default::default(),
                };
                transaction.native.restart(submission.run())?;
                transaction.native_open = true;
                transaction.question_enabled = true;
                let old = std::mem::replace(
                    dispatch,
                    super::foreground_dispatch::TurnTransaction::Transitioning,
                );
                let super::foreground_dispatch::TurnTransaction::Finalizing {
                    transaction,
                    admission,
                } = old
                else {
                    unreachable!("finalization owner checked above")
                };
                *dispatch = super::foreground_dispatch::TurnTransaction::Running {
                    transaction,
                    admission,
                };
                Ok(ForegroundAction::Wait)
            }
            ForegroundSignal::FinalizeChecksRequested => {
                self.prepare_foreground_final_checks(transaction, admission)
            }
            ForegroundSignal::FinalizeCheckContinuationRequested => {
                if finalization.collection.is_some() {
                    finalization.pending_check_action = None;
                    finalization.pending_stale_continuation = None;
                    if finalization.phase == FinalizationPhase::ResumeStale {
                        finalization.resume_stopped(ProviderError::Cancelled)?;
                        return Ok(ForegroundAction::Wait);
                    }
                    let checks = finalization
                        .checks
                        .as_mut()
                        .context("cancelled check continuation is missing")?;
                    let result = self.take_automatic_check_result(checks);
                    return self.prepare_final_response(finalization, admission.request.id, result);
                }
                if finalization.phase == FinalizationPhase::ResumeStale {
                    if self
                        .questions
                        .snapshot()?
                        .required_in_exchange(&transaction.state.interaction.id)
                    {
                        finalization.phase = FinalizationPhase::WaitingStaleQuestion;
                        transaction.question_enabled = true;
                        return Ok(ForegroundAction::Wait);
                    }
                    let (request, command, retry) = finalization
                        .pending_stale_continuation
                        .take()
                        .context("stale continuation input is missing")?;
                    let interaction = &mut transaction.state.interaction;
                    if interaction.state() == ExchangeState::Complete {
                        interaction.revalidate_host_settlement(&transaction.state.scope)?;
                        self.store.save_exchange(interaction)?;
                    }
                    transaction.request = request.clone();
                    let submission = ProviderSubmission {
                        request,
                        engine: transaction.engine.clone(),
                        sink: transaction.provider_event_sink.clone(),
                        trace: self.trace.clone(),
                        store: self.submission_store.clone(),
                        continuation: command,
                        settlement: transaction.settlement.clone(),
                        retry,
                    };
                    transaction.native.restart(submission.run())?;
                    transaction.native_open = true;
                    transaction.question_enabled = true;
                    let old = std::mem::replace(dispatch, TurnTransaction::Transitioning);
                    let TurnTransaction::Finalizing {
                        transaction,
                        admission,
                    } = old
                    else {
                        unreachable!("finalization owner checked above")
                    };
                    *dispatch = TurnTransaction::Running {
                        transaction,
                        admission,
                    };
                    return Ok(ForegroundAction::Wait);
                }
                match finalization
                    .pending_check_action
                    .take()
                    .context("automatic check continuation is missing")?
                {
                    check_admission::AutomaticCheckAction::Revalidate => {
                        if let Some(checks) = finalization.checks.as_mut() {
                            let (_, mut events) = self.take_automatic_check_result(checks);
                            finalization.events.append(&mut events);
                        }
                        let checkout = finalization.settlement.checkout()?;
                        checkout
                            .ticket()
                            .context("host settlement ticket is missing")?
                            .retire_for_refresh();
                        finalization.phase = FinalizationPhase::RefreshSettlement;
                        Ok(ForegroundAction::Effect(ForegroundJob::SettlementRefresh {
                            engine: transaction.engine.clone(),
                            scope: transaction.state.scope.clone(),
                            checkout,
                        }))
                    }
                    check_admission::AutomaticCheckAction::Repair {
                        prompt,
                        change_owner,
                    } => {
                        let interaction = &mut transaction.state.interaction;
                        let latest = self
                            .store
                            .latest_exchange_frontier(&self.session.id)?
                            .context("automatic repair exchange disappeared")?;
                        anyhow::ensure!(
                            latest.id == interaction.id
                                && latest.state
                                    == if self.store.uses_event_history() {
                                        ExchangeState::Finalizing
                                    } else {
                                        ExchangeState::Complete
                                    }
                                && interaction.check_owner.as_deref()
                                    == Some(change_owner.as_str()),
                            "automatic repair owner changed"
                        );
                        let checks = finalization
                            .checks
                            .as_mut()
                            .context("automatic repair transaction is missing")?;
                        self.record_automatic_repair_exchange(checks, interaction, &change_owner)?;
                        if self.store.uses_event_history() {
                            finalization.closing_checkpoint = None;
                        } else {
                            interaction.revalidate_host_settlement(&transaction.state.scope)?;
                            self.store.save_exchange(interaction)?;
                        }
                        let request = self.refresh_owned_continuation_request(
                            &transaction.request,
                            ProviderInput::kind(forge_provider_api::forge::TurnKind::CheckRepair {
                                repair: prompt,
                            }),
                            PromptMode::Chat,
                        )?;
                        let applied = AppliedProviderEvent::Timeline(
                            self.reconcile_committed_live_interaction(interaction)?,
                        );
                        let delivery = self.prepare_provider_delivery(applied)?;
                        finalization.repair_request = Some(request);
                        finalization.phase = FinalizationPhase::CheckRepairPublication;
                        Ok(ForegroundAction::Effect(
                            ForegroundJob::CheckRepairPublication(delivery),
                        ))
                    }
                    _ => anyhow::bail!("unexpected automatic check continuation"),
                }
            }
            ForegroundSignal::CheckRepairPublished(result) => {
                anyhow::ensure!(
                    finalization.phase == FinalizationPhase::CheckRepairPublication,
                    "automatic repair publication was not pending"
                );
                admission.events.extend(result?);
                if finalization.collection.is_some() {
                    finalization.repair_request = None;
                    finalization.resume_stopped(ProviderError::Cancelled)?;
                    return Ok(ForegroundAction::Wait);
                }
                let request = finalization
                    .repair_request
                    .take()
                    .context("automatic repair request is missing")?;
                transaction.mode = request.mode;
                transaction.request = request.clone();
                let submission = ProviderSubmission {
                    request,
                    engine: transaction.engine.clone(),
                    sink: transaction.provider_event_sink.clone(),
                    trace: self.trace.clone(),
                    store: self.submission_store.clone(),
                    continuation: None,
                    settlement: transaction.settlement.clone(),
                    retry: Default::default(),
                };
                transaction.native.restart(submission.run())?;
                transaction.native_open = true;
                transaction.question_enabled = true;
                finalization.repair_active = true;
                let old = std::mem::replace(
                    dispatch,
                    super::foreground_dispatch::TurnTransaction::Transitioning,
                );
                let super::foreground_dispatch::TurnTransaction::Finalizing {
                    transaction,
                    admission,
                } = old
                else {
                    unreachable!("finalization owner checked above")
                };
                *dispatch = super::foreground_dispatch::TurnTransaction::Running {
                    transaction,
                    admission,
                };
                Ok(ForegroundAction::Wait)
            }
            ForegroundSignal::AutomaticCheckRefreshed(result) => {
                let checks = finalization
                    .checks
                    .as_mut()
                    .context("automatic check transaction is missing")?;
                let action = if self.store.uses_event_history() && finalization.collection.is_some()
                {
                    check_admission::AutomaticCheckAction::Finish(
                        self.take_automatic_check_result(checks),
                    )
                } else {
                    self.apply_automatic_check_refresh(checks, (*result)?)?
                };
                self.apply_final_check_action(finalization, admission.request.id, action)
            }
            ForegroundSignal::AutomaticCheckCompleted(result) => {
                let checks = finalization
                    .checks
                    .as_mut()
                    .context("automatic check transaction is missing")?;
                let action = if self.store.uses_event_history() && finalization.collection.is_some()
                {
                    check_admission::AutomaticCheckAction::Finish(
                        self.take_automatic_check_result(checks),
                    )
                } else {
                    self.apply_automatic_check_result(checks, (*result)?)?
                };
                self.apply_final_check_action(finalization, admission.request.id, action)
            }
            ForegroundSignal::FinalResponsePublished(result) => {
                admission.events.extend(result?);
                match finalization.phase {
                    FinalizationPhase::CheckDiagnostic => {
                        let result = finalization
                            .check_result
                            .take()
                            .context("check diagnostic result is missing")?;
                        self.apply_final_check_action(
                            finalization,
                            admission.request.id,
                            check_admission::AutomaticCheckAction::Finish(result),
                        )
                    }
                    FinalizationPhase::FinalPublication => {
                        finalization.exchange_event_published = true;
                        finalization.phase = FinalizationPhase::FinalDrain;
                        Ok(ForegroundAction::WaitForPublicationDrain)
                    }
                    _ => anyhow::bail!("unexpected final response publication"),
                }
            }
            ForegroundSignal::AutoCompactionPublished(result) => {
                admission.events.extend(result?);
                match finalization.phase {
                    FinalizationPhase::AutoCompactionStart => {
                        let job = finalization
                            .auto_compaction_job
                            .take()
                            .context("automatic compaction job is missing")?;
                        if finalization.collection.is_some() {
                            let (delivery, _, _) = self.commit_owned_compaction(job.cancel())?;
                            finalization.phase = FinalizationPhase::AutoCompactionEnd;
                            return Ok(ForegroundAction::Effect(
                                ForegroundJob::AutoCompactionPublication(delivery),
                            ));
                        }
                        finalization.phase = FinalizationPhase::AutoCompactionRunning;
                        Ok(ForegroundAction::Effect(ForegroundJob::Compaction(
                            Box::new(job),
                        )))
                    }
                    FinalizationPhase::AutoCompactionEnd => {
                        let result = finalization
                            .check_result
                            .take()
                            .context("automatic compaction result is missing")?;
                        self.prepare_final_response(finalization, admission.request.id, result)
                    }
                    _ => anyhow::bail!("unexpected automatic compaction publication"),
                }
            }
            ForegroundSignal::CompactionCompleted(result) => {
                anyhow::ensure!(
                    finalization.phase == FinalizationPhase::AutoCompactionRunning,
                    "automatic compaction is not running"
                );
                let (delivery, error, provenance) = self.commit_owned_compaction(*result)?;
                anyhow::ensure!(
                    matches!(
                        provenance,
                        compaction::CompactionProvenance::Automatic { .. }
                    ),
                    "compaction provenance changed"
                );
                if let Some(error) = error {
                    let (_, events) = finalization
                        .check_result
                        .as_mut()
                        .context("automatic compaction result is missing")?;
                    events.push(self.event(
                        "background_error",
                        json!({"error":format!("Automatic compaction failed: {error:#}")}),
                    )?);
                }
                finalization.phase = FinalizationPhase::AutoCompactionEnd;
                Ok(ForegroundAction::Effect(
                    ForegroundJob::AutoCompactionPublication(delivery),
                ))
            }
            ForegroundSignal::Checkpoint(result) => {
                let runtime = transaction
                    .state
                    .runtime
                    .as_mut()
                    .context("finalization runtime is missing")?;
                finalization.initial_checkpoint_completed(
                    self,
                    runtime,
                    &mut transaction.state.interaction,
                    result,
                )
            }
            ForegroundSignal::FinalCheckpoint(result) => {
                let action = finalization.checkpoint_completed(
                    self,
                    &mut transaction.state.interaction,
                    result,
                )?;
                if finalization.phase == FinalizationPhase::FinalDrain {
                    return self.complete_foreground_publication(transaction, admission);
                }
                Ok(action)
            }
            ForegroundSignal::SettlementCommitted(result) => {
                let native_outcome = match &result {
                    Ok(()) => "succeeded",
                    Err(crate::provider::session_execution::SettlementError::Stale) => "stale",
                    Err(crate::provider::session_execution::SettlementError::Unavailable) => {
                        "unavailable"
                    }
                    Err(crate::provider::session_execution::SettlementError::Provider(_)) => {
                        "provider_failed"
                    }
                };
                let trace = self.trace.clone();
                let session_id = self.session.id.clone();
                let settlement_stage = |phase: &'static str| {
                    trace.record(
                        &session_id,
                        "exchange.turn.settlement",
                        json!({
                            "phase":phase, "outcome":native_outcome,
                        }),
                    );
                };
                settlement_stage("native_commit");
                let action = finalization.settlement_committed(
                    transaction.engine.clone(),
                    transaction.state.scope.clone(),
                    result,
                )?;
                if !finalization.is_complete() {
                    return Ok(action);
                }
                let interaction = &mut transaction.state.interaction;
                let closed_indexed_root = self.store.uses_event_history()
                    && interaction.state() == ExchangeState::Finalizing;
                if closed_indexed_root {
                    let outcome = if matches!(
                        finalization.collection,
                        Some(ForegroundCollection::Cancel(_))
                    ) {
                        crate::exchange::ExchangeOutcome::Cancelled
                    } else {
                        finalization
                            .closing_outcome
                            .context("missing admitted close outcome")?
                    };
                    if let Some(checkpoint) = finalization.closing_checkpoint.take() {
                        anyhow::ensure!(
                            matches!(
                                self.commit_final_checkpoint_as(
                                    interaction,
                                    checkpoint,
                                    outcome,
                                    Some(&mut admission.events)
                                )?,
                                checkpoint_settlement::FinalCheckpointCommit::Committed(_)
                            ),
                            "closing checkpoint became stale after native settlement"
                        );
                    } else {
                        self.close_foreground_without_checkpoint(
                            interaction,
                            outcome,
                            &mut admission.events,
                        )?;
                    }
                    admission.events.push(self.event(
                        "exchange_complete",
                        json!({
                            "id": interaction.id, "state": interaction.state(),
                        }),
                    )?);
                    if let Some(response) = finalization.prepared_response.as_mut()
                        && let Some(mut result) = response.result().cloned()
                    {
                        if let Some(state) = result.pointer_mut("/exchange/state") {
                            *state = json!(interaction.state());
                        }
                        if let Some(session) = result.get_mut("session") {
                            *session = json!(self.session_view()?);
                        }
                        *response = Response::success(response.id, result)?;
                    }
                }
                settlement_stage("prepared_response");
                anyhow::ensure!(
                    finalization.prepared_response.is_some(),
                    "settled response is missing"
                );
                settlement_stage("runtime_ownership");
                anyhow::ensure!(
                    self.exchange_runtime.is_none(),
                    "another foreground runtime is already installed"
                );
                settlement_stage("background_observation");
                transaction.session_events.monitor_background(
                    transaction.state.scope.clone(),
                    transaction.native.watchdog.clone(),
                    self.provider.clone(),
                )?;
                settlement_stage("host_settlement_release");
                self.clear_host_settlement(&transaction.settlement)?;
                self.discard_answered_timeout_feedback(&transaction.state.interaction)?;
                let response = finalization
                    .prepared_response
                    .take()
                    .context("settled response is missing")?;
                if transaction.state.interaction.awaiting_input()
                    || finalization.waiting_for_check_results
                {
                    self.exchange_runtime = transaction.state.runtime.take();
                } else {
                    transaction.state.runtime.take();
                }
                let mut events = std::mem::take(&mut admission.events);
                finalization.submission.take();
                transaction.steering.active.retire();
                let old = std::mem::replace(dispatch, TurnTransaction::Transitioning);
                let TurnTransaction::Finalizing {
                    transaction,
                    mut admission,
                } = old
                else {
                    unreachable!("finalization owner checked above")
                };
                let mut transaction = transaction;
                settlement_stage("check_lifecycle_release");
                transaction._check_lease.bind_lifecycle(None)?;
                transaction.delivery_sink = None;
                admission.sink = None;
                if closed_indexed_root {
                    self.publish_indexed_settlement(transaction.state.interaction, &mut events)?;
                }
                drop(admission);
                *dispatch = super::foreground_dispatch::TurnTransaction::Done(DispatchResult {
                    response,
                    event: events,
                });
                settlement_stage("completed");
                Ok(ForegroundAction::Finish)
            }
            ForegroundSignal::SettlementReady { checkout, ready } => {
                finalization.settlement_refreshed(checkout, *ready)?;
                self.collect_foreground_observations(transaction)?;
                Ok(ForegroundAction::Wait)
            }
            _ => anyhow::bail!("unexpected finalization signal"),
        }
    }

    /// Stage completion effects under the retained host settlement authority.
    fn prepare_foreground_host_effects(
        &mut self,
        transaction: &mut ForegroundTransaction,
        admission: &mut foreground_dispatch::ForegroundAdmission,
    ) -> Result<ForegroundAction> {
        if transaction.pending_execution_phase.is_some()
            && transaction
                .finalization
                .as_ref()
                .context("finalization envelope is missing")?
                .phase_checkpoint
                .is_none()
        {
            return Ok(ForegroundAction::Effect(ForegroundJob::TerminalWorkspace(
                Box::new(self.prepare_workspace_capture()),
            )));
        }
        if let Some(pending) = transaction.pending_execution_phase.as_ref() {
            let outcome = &transaction
                .finalization
                .as_ref()
                .context("finalization envelope is missing")?
                .outcome;
            if outcome.is_ok()
                && crate::task::latest_turn_completed_normally(&transaction.state.interaction)
                && !self.requires_explicit_continuation(&transaction.state.interaction)?
            {
                let checkpoint = transaction
                    .finalization
                    .as_ref()
                    .and_then(|state| state.phase_checkpoint.as_ref())
                    .context("final workspace evidence is missing")?;
                let settled = match checkpoint {
                    Ok(workspace) => self
                        .settle_execution_phase(
                            (**pending).clone(),
                            workspace,
                            &mut transaction.state.interaction,
                        )
                        .map(drop),
                    Err(error) => Err(execution::CompletionRefused(format!(
                        "Completion could not capture the final workspace. {error:#}"
                    ))
                    .into()),
                };
                if let Err(error) = settled {
                    if !error.is::<execution::CompletionRefused>()
                        && !error.is::<crate::task::StaleTask>()
                    {
                        return Err(error);
                    }
                    let reason = error.to_string();
                    self.store.reject_terminal_request(
                        &self.session.id,
                        pending.request_id(),
                        &reason,
                    )?;
                    if let Some(execution::ExecutionCapture { permit, mut record }) =
                        self.capture_execution()?
                        && permit.task_id() == pending.task_id()
                        && record.state == crate::plan::PlanExecutionState::Active
                    {
                        if !record.findings.contains(&reason) {
                            record.findings.push(reason);
                        }
                        self.task_controller.apply(
                            &mut self.store,
                            &permit,
                            crate::task::TaskEvent::ExecutionUpdated(Box::new(record)),
                            self.clock.now_ms(),
                        )?;
                    }
                }
            } else {
                self.store.reject_terminal_request(
                    &self.session.id,
                    pending.request_id(),
                    "original turn did not complete normally or was stopped",
                )?;
                self.trace.record(
                    &self.session.id,
                    "execution.request_rejected",
                    json!({
                        "exchange_id": transaction.state.interaction.id,
                        "reason": "the original turn did not complete normally or was stopped",
                    }),
                );
            }
        }
        transaction.pending_execution_phase = None;
        transaction
            .finalization
            .as_mut()
            .context("finalization envelope is missing")?
            .phase_checkpoint = None;
        let finalization = transaction
            .finalization
            .as_mut()
            .context("finalization envelope is missing")?;
        // Revalidate the retained exchange before applying completion effects.
        if finalization.needs_host_revalidation {
            let latest = self
                .store
                .latest_exchange_frontier(&self.session.id)?
                .context("settlement exchange disappeared")?;
            anyhow::ensure!(
                latest.id == transaction.state.interaction.id,
                "settlement exchange was superseded"
            );
            if transaction.state.interaction.state() == ExchangeState::Complete {
                anyhow::ensure!(
                    latest.state == ExchangeState::Complete
                        && latest.turn_count == transaction.state.interaction.turn.len()
                        && latest.last_turn.as_ref()
                            == transaction
                                .state
                                .interaction
                                .turn
                                .last()
                                .map(|turn| turn.provider()),
                    "settlement exchange changed during revalidation"
                );
                transaction
                    .state
                    .interaction
                    .revalidate_host_settlement(&transaction.state.scope)?;
                self.store.save_exchange(&transaction.state.interaction)?;
            }
            finalization.needs_host_revalidation = false;
        }
        // Stage the terminal metadata and effects without consuming settlement authority.
        let mut output = match &finalization.outcome {
            Ok(output) => output.clone(),
            Err(ProviderError::Cancelled | ProviderError::Interrupted) => {
                let native = forge_provider_api::completion::ProviderCompletion {
                    provider_session_id: self
                        .session
                        .provider_session_id
                        .clone()
                        .map(TryInto::try_into)
                        .transpose()?
                        .or_else(|| transaction.request.provider_session_id.clone()),
                    capability: self.capability.clone(),
                    ..Default::default()
                };
                let mut output = ProviderCompletion::default();
                for batch in finalization.settlement.batches()? {
                    output.merge_execution(batch.completion);
                }
                // Keep the advertised binding metadata and accumulate evidence from the host batches.
                output.merge_native(native);
                output
            }
            Err(error) => {
                return Err(anyhow::anyhow!(
                    "native completion failed before host application: {error}"
                ));
            }
        };
        if output.goal_control.is_some()
            && (finalization.outcome.is_err()
                || !crate::task::latest_turn_completed_normally(&transaction.state.interaction)
                || self.requires_explicit_continuation(&transaction.state.interaction)?)
        {
            output.goal_control.take();
            finalization.goal_request_rejected = true;
            self.trace.record(
                &self.session.id,
                "goal.request_rejected",
                json!({
                    "exchange_id": transaction.state.interaction.id,
                    "reason": "the original turn did not complete normally or was stopped",
                }),
            );
        }
        output.dispatched_task_permit = transaction.dispatched_task_permit.clone();
        output.dispatched_execution_id = transaction.dispatched_execution_id.clone();
        output.dispatched_entry_id = transaction.dispatched_entry_id.clone();
        let mut staged = self.stage_host_completion(
            &mut transaction.state.interaction,
            output,
            finalization.mode,
        )?;
        if staged.output.goal_control.is_some()
            && staged.output.plan_question.is_none()
            && self.question_discussion
            && !self.questions.snapshot()?.required_pending()
            && let Some(discussion) = admission.question_discussion.take()
        {
            self.finish_question_discussion(discussion)?;
        }
        if !staged.output.plan_edit.is_empty() || !staged.output.design_patch.is_empty() {
            let plan_id = self
                .current_plan_id()?
                .context("planning turn has no active canonical plan")?;
            let plan = self
                .store
                .load_plan(&plan_id)?
                .context("planning turn has no active canonical plan")?;
            let permit = staged
                .output
                .dispatched_task_permit
                .clone()
                .context("planning effects have no task authority")?;
            let mut queue =
                foreground_plan_effect::PlanMutationQueue::new(&mut staged, plan, permit)?;
            let job = queue
                .next_job(self)?
                .context("planning effect queue is empty")?;
            finalization.staged = Some(staged);
            finalization.plan_mutations = Some(queue);
            return Ok(ForegroundAction::Effect(ForegroundJob::PlanMutation(
                Box::new(job),
            )));
        }
        let ordinary_chat = staged.mode == PromptMode::Chat
            && staged.expected_effects.is_empty()
            && staged.output.plan_submit.is_none()
            && staged.output.plan_question.is_none()
            && staged.output.plan_read.is_none()
            && staged.output.question_answer.is_none()
            && staged.output.question_withdrawal.is_none()
            && staged.output.goal_control.is_none()
            && staged.output.dispatched_task_permit.is_none()
            && transaction.state.interaction.elicitation().is_none()
            && !transaction.state.interaction.awaiting_input()
            && self.task_controller.current()?.is_none();
        if ordinary_chat {
            self.session.updated_at_ms = self.clock.now_ms();
            self.save_session()?;
            finalization
                .settlement
                .seal_effects(&staged.expected_effects)?;
            finalization.staged = Some(staged);
            return finalization.effects_applied();
        }
        let planning_without_controls =
            matches!(staged.mode, PromptMode::Plan | PromptMode::PlanDiscussion)
                && staged.expected_effects.is_empty()
                && staged.output.plan_submit.is_none()
                && staged.output.plan_question.is_none()
                && staged.output.question_answer.is_none()
                && staged.output.question_withdrawal.is_none()
                && staged.output.goal_control.is_none();
        if planning_without_controls {
            if let Some(requested) = staged.output.plan_read.take() {
                anyhow::ensure!(
                    self.current_plan_id()?.as_deref() == Some(requested.as_str()),
                    "requested plan is not active"
                );
            }
            self.session.updated_at_ms = self.clock.now_ms();
            self.save_session()?;
            finalization
                .settlement
                .seal_effects(&staged.expected_effects)?;
            finalization.staged = Some(staged);
            return finalization.effects_applied();
        }
        finalization.staged = Some(staged);
        if let Some(action) = self.schedule_plan_submission(finalization)? {
            return Ok(action);
        }
        if let Some(action) = self.schedule_plan_question(finalization)? {
            return Ok(action);
        }
        if let Some(action) =
            self.apply_nonplan_question(finalization, &mut transaction.state.interaction)?
        {
            return Ok(action);
        }
        self.schedule_remaining_host_effects(finalization, &transaction.state.interaction)
    }

    /// Stage automatic checks after completion effects have been published.
    fn prepare_foreground_final_checks(
        &mut self,
        transaction: &mut ForegroundTransaction,
        admission: &mut foreground_dispatch::ForegroundAdmission,
    ) -> Result<ForegroundAction> {
        let finalization = transaction
            .finalization
            .as_mut()
            .context("finalization envelope is missing")?;
        // Finish admission bookkeeping before constructing automatic check ownership.
        anyhow::ensure!(
            finalization.phase == FinalizationPhase::ChecksRequested,
            "automatic checks were not requested"
        );
        if !finalization.admission_postprocessed {
            if admission.reset_check_setup {
                self.check_setup = false;
                admission.reset_check_setup = false;
            }
            if let Some(discussion) = admission.question_discussion.take() {
                self.finish_question_discussion(discussion)?;
            }
            if let crate::input::InputPurpose::QuestionContinuation { exchange_id } =
                &admission.purpose
            {
                self.questions.chat_continuation_completed(exchange_id)?;
            }
            finalization.admission_postprocessed = true;
        }
        let interaction = &transaction.state.interaction;
        let value = json!({ "exchange": {"id": interaction.id, "state": interaction.state()},
            "session": self.session_view()?, "capability": self.capability });
        let mut events = std::mem::take(&mut finalization.events);
        if !finalization.exchange_event_published && !finalization.exchange_event_staged {
            events.push(self.event(
                if interaction.awaiting_input() || !interaction.is_finished() {
                    "exchange_updated"
                } else {
                    "exchange_complete"
                },
                json!({"id": interaction.id, "state": interaction.state()}),
            )?);
            finalization.exchange_event_staged = true;
        }
        if finalization.waiting_for_check_results {
            return self.prepare_final_response(
                finalization,
                admission.request.id,
                (value, events),
            );
        }
        if finalization.repair_active
            && finalization.collection.is_none()
            && !self.requires_explicit_continuation(interaction)?
        {
            let checks = finalization
                .checks
                .as_mut()
                .context("automatic repair transaction is missing")?;
            let action = self.apply_automatic_check_repair(checks, (value, events))?;
            finalization.repair_active = false;
            return self.apply_final_check_action(finalization, admission.request.id, action);
        }
        // Collection can race a successful native terminal. Its owner still
        // forbids new work; waiting for newly admitted checks would deadlock
        // the command that must release that admission gate.
        let (checks, action) = if admission.automatic_check_owner.is_some()
            || finalization.collection.is_some()
            || self.requires_explicit_continuation(interaction)?
            || matches!(
                finalization.outcome,
                Err(ProviderError::Cancelled | ProviderError::Interrupted)
            ) {
            (
                None,
                check_admission::AutomaticCheckAction::Finish((value, events)),
            )
        } else if self.store.uses_event_history() {
            self.begin_foreground_automatic_checks(
                (value, events),
                finalization.mode,
                &interaction.id,
            )?
        } else {
            self.begin_automatic_checks((value, events), finalization.mode, Some(&interaction.id))?
        };
        if self.store.uses_event_history() || finalization.pending_stale_continuation.is_some() {
            finalization.checks = checks;
        } else if let Some(mut checks) = checks {
            let result = self.take_automatic_check_result(&mut checks);
            admission.completion_checks = Some(
                crate::checks::owner::AutomaticCheckRequest::Prepared(Box::new((checks, action))),
            );
            return self.apply_final_check_action(
                finalization,
                admission.request.id,
                AutomaticCheckAction::Finish(result),
            );
        }
        self.apply_final_check_action(finalization, admission.request.id, action)
    }

    /// Advance checkpoint or settlement ownership after publication drains.
    fn complete_foreground_publication(
        &mut self,
        transaction: &mut ForegroundTransaction,
        admission: &mut foreground_dispatch::ForegroundAdmission,
    ) -> Result<ForegroundAction> {
        let finalization = transaction
            .finalization
            .as_mut()
            .context("finalization envelope is missing")?;
        // Commit the final publication barrier or admit an owned continuation.
        if finalization.phase == FinalizationPhase::FinalDrain {
            if self.store.uses_event_history()
                && finalization.checkpoint_needs_refresh
                && finalization.closing_checkpoint.is_some()
            {
                let exchange = &transaction.state.interaction;
                let outcome = exchange
                    .finalization_outcome()
                    .context("missing admitted close outcome")?;
                let job = self.prepare_final_checkpoint(exchange, outcome)?;
                finalization.checkpoint_needs_refresh = false;
                finalization.phase = FinalizationPhase::SettlementCheckpoint;
                return Ok(ForegroundAction::Effect(ForegroundJob::FinalCheckpoint(
                    Box::new(job),
                )));
            }
            let action = finalization.checks_delivered()?;
            if let ForegroundAction::Effect(ForegroundJob::SettlementCommit {
                cell,
                mut requirement,
                mut undispatched,
            }) = action
            {
                if finalization.collection.is_some()
                    && matches!(finalization.outcome, Err(ProviderError::Cancelled))
                    && let Some(receipt) = &transaction.request.submission
                {
                    use crate::provider::submission::SubmissionRetirement;
                    requirement = match receipt.retire_prepared()? {
                        SubmissionRetirement::Cancelled => {
                            SettlementRequirement::CollectedUndispatched
                        }
                        SubmissionRetirement::Sending | SubmissionRetirement::Accepted => {
                            SettlementRequirement::Native
                        }
                    };
                }
                // Retention preserves event ownership, never a pending input reply.
                // End admission before draining so no command can enter the retired lane.
                transaction.steering.active.retire();
                undispatched.extend(transaction.steering.deferred.drain(..));
                while let Some(input) = transaction.steering.active.try_receive() {
                    undispatched.push(input);
                }
                return Ok(ForegroundAction::Effect(ForegroundJob::SettlementCommit {
                    cell,
                    requirement,
                    undispatched,
                }));
            }
            return Ok(action);
        }
        let native_stopped = self.requires_explicit_continuation(&transaction.state.interaction)?;
        if !native_stopped
            && let Some((request, events)) = self.prepare_owned_clarification(
                &mut transaction.state.interaction,
                &transaction.request,
                admission,
            )?
        {
            let mut delivery = self.prepare_provider_delivery(AppliedProviderEvent::None)?;
            delivery.events = events;
            finalization.clarification_request = Some(request);
            finalization.phase = FinalizationPhase::ClarificationPublication;
            return Ok(ForegroundAction::Effect(
                ForegroundJob::ClarificationPublication(delivery),
            ));
        }
        // Only this exchange's own stopped turn interrupts it. A stopped descendant still blocks
        // automatic continuation above, but the parent itself completed its work.
        let own_turn_stopped = transaction
            .state
            .interaction
            .turn
            .last()
            .is_some_and(|turn| turn.requires_explicit_continuation());
        // A user's cancel ends the exchange even when its own turn had already completed, as
        // when the parent was waiting for its children: the exchange stopped before its work
        // finished, and reading it as complete hid the cancel.
        let cancelled = matches!(
            finalization.collection,
            Some(ForegroundCollection::Cancel(_))
        );
        let outcome = match &finalization.outcome {
            Ok(_) if cancelled => crate::exchange::ExchangeOutcome::Cancelled,
            Ok(_) if own_turn_stopped => crate::exchange::ExchangeOutcome::Interrupted,
            Ok(_) => crate::exchange::ExchangeOutcome::Complete,
            Err(ProviderError::Cancelled) => crate::exchange::ExchangeOutcome::Cancelled,
            Err(ProviderError::Interrupted) => crate::exchange::ExchangeOutcome::Interrupted,
            Err(_) => crate::exchange::ExchangeOutcome::Failed,
        };
        if outcome == crate::exchange::ExchangeOutcome::Complete
            && let Some(planning) = admission.planning.as_ref()
        {
            let interaction = &transaction.state.interaction;
            let turn = crate::task::TaskTurnId {
                exchange_ordinal: interaction.ordinal,
                turn_ordinal: interaction.turn.len(),
            };
            if finalization.planning_observed_turn.as_ref() != Some(&turn) {
                self.retain_owned_planning_progress(planning, interaction)?;
                finalization.planning_observed_turn = Some(turn);
            }
        }
        let runtime = transaction
            .state
            .runtime
            .as_mut()
            .context("finalization runtime is missing")?;
        finalization.effects_delivered(self, runtime, &mut transaction.state.interaction, outcome)
    }

    /// Advance automatic checks without retaining the broker during discovery or execution.
    fn apply_final_check_action(
        &mut self,
        finalization: &mut ForegroundFinalization,
        request_id: u64,
        action: check_admission::AutomaticCheckAction,
    ) -> Result<ForegroundAction> {
        use check_admission::AutomaticCheckAction;
        if finalization.collection.is_some()
            && matches!(
                &action,
                AutomaticCheckAction::Refresh(_)
                    | AutomaticCheckAction::Run(_)
                    | AutomaticCheckAction::Repair { .. }
                    | AutomaticCheckAction::Revalidate
            )
        {
            let checks = finalization
                .checks
                .as_mut()
                .context("cancelled automatic check transaction is missing")?;
            let result = self.take_automatic_check_result(checks);
            finalization.pending_check_action = None;
            finalization.pending_stale_continuation = None;
            return self.prepare_final_response(finalization, request_id, result);
        }
        match action {
            AutomaticCheckAction::Refresh(job) => Ok(ForegroundAction::Effect(
                ForegroundJob::AutomaticCheckRefresh(Box::new(job)),
            )),
            AutomaticCheckAction::Run(job) => {
                finalization.checkpoint_needs_refresh = true;
                Ok(ForegroundAction::Effect(ForegroundJob::AutomaticCheckRun(
                    job,
                )))
            }
            AutomaticCheckAction::Publish { update, result } => {
                finalization.check_result = Some(result);
                finalization.phase = FinalizationPhase::CheckDiagnostic;
                let delivery =
                    self.prepare_provider_delivery(AppliedProviderEvent::Update(*update))?;
                Ok(ForegroundAction::Effect(
                    ForegroundJob::FinalResponsePublication(delivery),
                ))
            }
            AutomaticCheckAction::Finish(result) => {
                if finalization.pending_stale_continuation.is_some() {
                    finalization.events.extend(result.1);
                    finalization.check_continuation_requested = false;
                    finalization.phase = FinalizationPhase::ResumeStale;
                    Ok(ForegroundAction::Wait)
                } else {
                    self.prepare_final_compaction(finalization, request_id, result)
                }
            }
            action @ (AutomaticCheckAction::Repair { .. } | AutomaticCheckAction::Revalidate) => {
                finalization.pending_check_action = Some(action);
                finalization.check_continuation_requested = false;
                Ok(ForegroundAction::Wait)
            }
        }
    }

    fn prepare_final_compaction(
        &mut self,
        finalization: &mut ForegroundFinalization,
        request_id: u64,
        mut result: (Value, Vec<SessionEvent>),
    ) -> Result<ForegroundAction> {
        if finalization.mode != PromptMode::Background
            && finalization.collection.is_none()
            && !matches!(
                finalization.outcome,
                Err(ProviderError::Cancelled | ProviderError::Interrupted)
            )
        {
            match self.prepare_automatic_compaction() {
                Ok(Some((job, delivery))) => {
                    finalization.auto_compaction_job = Some(job);
                    finalization.check_result = Some(result);
                    finalization.phase = FinalizationPhase::AutoCompactionStart;
                    return Ok(ForegroundAction::Effect(
                        ForegroundJob::AutoCompactionPublication(delivery),
                    ));
                }
                Ok(None) => {}
                Err(error) => result.1.push(self.event(
                    "background_error",
                    json!({"error":format!("Automatic compaction failed: {error:#}")}),
                )?),
            }
        }
        self.prepare_final_response(finalization, request_id, result)
    }

    fn prepare_final_response(
        &mut self,
        finalization: &mut ForegroundFinalization,
        request_id: u64,
        (value, mut events): (Value, Vec<SessionEvent>),
    ) -> Result<ForegroundAction> {
        self.refresh_input_schedule()?;
        self.active_wait_projection = None;
        let response = if matches!(finalization.outcome, Err(ProviderError::Interrupted)) {
            Response::failure(request_id, "turn_interrupted", "Provider turn interrupted")
        } else if matches!(finalization.outcome, Err(ProviderError::Cancelled)) {
            let message = if finalization.collection == Some(ForegroundCollection::Restart) {
                "Turn interrupted to apply configuration"
            } else {
                "Turn cancelled by user"
            };
            let code = if finalization.collection == Some(ForegroundCollection::Restart) {
                "turn_reconfigured"
            } else {
                "turn_cancelled"
            };
            Response::failure(request_id, code, message)
        } else {
            Response::success(request_id, value)?
        };
        let patch = self.reconcile_after_dispatch()?;
        let mut delivery = self.prepare_provider_delivery(AppliedProviderEvent::Timeline(patch))?;
        events.append(&mut delivery.events);
        delivery.events = events;
        finalization.prepared_response = Some(response);
        finalization.phase = FinalizationPhase::FinalPublication;
        Ok(ForegroundAction::Effect(
            ForegroundJob::FinalResponsePublication(delivery),
        ))
    }

    /// Retain progress from the recorded planning response for exchange close.
    fn retain_owned_planning_progress(
        &mut self,
        context: &foreground_dispatch::PlanningContext,
        interaction: &Exchange,
    ) -> Result<()> {
        let Some(current) = self.task_controller.current()?.filter(|task| matches!(&task.workflow,
            crate::task::WorkflowSnapshot::Plan { plan } if plan.artifact.id == context.plan_id && !plan.paused)) else { return Ok(()) };
        if context.permit.validate_observation(Some(&current)).is_err() {
            return Ok(());
        }
        let crate::task::WorkflowSnapshot::Plan { plan } = &current.workflow else {
            unreachable!()
        };
        if context.discussion && plan.artifact.state == PlanState::AwaitingReview {
            return Ok(());
        }
        let snapshot = self.questions.snapshot()?;
        if snapshot.required_pending() || snapshot.required_in_exchange(&interaction.id) {
            return Ok(());
        }
        // Plan observation ignores these turns too; checking first keeps setup from advancing on them.
        if !crate::task::latest_turn_completed_normally(interaction) {
            return Ok(());
        }
        let progressed = if context.configures_checks {
            // A setup turn that saved a validated configuration starts the retained planning
            // request; otherwise the observation below continues setup within its budget.
            // Progress is exactly that advance, which requires a recorded configuration save.
            // A digest comparison would disagree with it: re-approving identical checks
            // advances without changing the digest, and an unrecorded edit changes the
            // digest without saving setup.
            self.advance_configured_plan_now((Value::Null, Vec::new()))?;
            self.store
                .load_plan(&context.plan_id)?
                .is_some_and(|plan| plan.state != PlanState::ConfiguringChecks)
        } else {
            self.plan_file
                .read_working_document(&self.session.id, &context.plan_id)?
                .version
                != context.before_version
        };
        let Some(current) = self.task_controller.current()? else {
            return Ok(());
        };
        let document = self
            .plan_file
            .read_working_document(&self.session.id, &context.plan_id)?;
        let (draft_changed, _) = self
            .plan_file
            .authoring_progress(&self.session.id, &document)?;
        match self.task_controller.retain_plan_progress(
            &mut self.store,
            &current.permit(),
            interaction,
            progressed || draft_changed,
            self.clock.now_ms(),
        ) {
            Err(error) if error.is::<crate::task::StaleTask>() => Ok(()),
            result => result,
        }
    }

    /// Schedule the terminal plan revision only after its ordered edits have committed.
    fn schedule_plan_submission(
        &self,
        finalization: &mut ForegroundFinalization,
    ) -> Result<Option<ForegroundAction>> {
        let staged = finalization
            .staged
            .as_mut()
            .context("host completion is missing")?;
        let Some(request) = staged.output.plan_submit.as_ref().cloned() else {
            return Ok(None);
        };
        let id = staged
            .batches
            .as_ref()
            .and_then(|batches| {
                batches
                    .iter()
                    .rev()
                    .find(|batch| batch.completion.plan_submit.is_some())
            })
            .map(|batch| crate::provider::session_execution::HostEffectId {
                batch_revision: batch.revision,
                kind: crate::provider::session_execution::HostEffectKind::PlanSubmit,
                ordinal: 0,
            })
            .context("plan submission has no batch provenance")?;
        let permit = staged
            .output
            .dispatched_task_permit
            .clone()
            .context("plan submission task authority is missing")?;
        permit.validate(self.task_controller.current()?.as_ref())?;
        let plan = match &finalization.plan_current {
            Some(plan) => plan.clone(),
            None => {
                let id = self
                    .current_plan_id()?
                    .context("planning turn has no active canonical plan")?;
                self.store
                    .load_plan(&id)?
                    .context("planning turn has no active canonical plan")?
            }
        };
        let job = foreground_plan_effect::PlanSubmissionJob {
            log: crate::plan::submission_trace::SubmissionLog::new(
                self.trace.clone(),
                &self.session.id,
                &plan.id,
            ),
            call: None,
            store: self.plan_file.clone(),
            session_id: self.session.id.clone(),
            workspace: PathBuf::from(&self.session.workspace),
            plan: plan.clone(),
            request,
            id,
            cell: finalization.settlement.clone(),
            task_controller: self.task_controller.clone(),
            permit,
        };
        staged.output.plan_submit.take();
        finalization.plan_current = Some(plan);
        finalization.plan_submission_id = Some(id);
        Ok(Some(ForegroundAction::Effect(
            ForegroundJob::PlanSubmission(Box::new(job)),
        )))
    }

    fn schedule_plan_question(
        &self,
        finalization: &mut ForegroundFinalization,
    ) -> Result<Option<ForegroundAction>> {
        let staged = finalization
            .staged
            .as_mut()
            .context("host completion is missing")?;
        if staged.mode != PromptMode::Plan
            && !(staged.mode == PromptMode::PlanDiscussion && finalization.plan_mutations.is_some())
        {
            return Ok(None);
        }
        let Some(question) = staged.output.plan_question.as_ref().cloned() else {
            return Ok(None);
        };
        let id = staged
            .batches
            .as_ref()
            .and_then(|batches| {
                batches
                    .iter()
                    .rev()
                    .find(|batch| batch.completion.plan_question.is_some())
            })
            .map(|batch| crate::provider::session_execution::HostEffectId {
                batch_revision: batch.revision,
                kind: crate::provider::session_execution::HostEffectKind::PlanQuestion,
                ordinal: 0,
            })
            .context("plan question has no batch provenance")?;
        let permit = staged
            .output
            .dispatched_task_permit
            .as_ref()
            .context("plan question task authority is missing")?;
        permit.validate(self.task_controller.current()?.as_ref())?;
        let plan = match &finalization.plan_current {
            Some(plan) => plan.clone(),
            None => {
                let id = self
                    .current_plan_id()?
                    .context("planning turn has no active canonical plan")?;
                self.store
                    .load_plan(&id)?
                    .context("planning turn has no active canonical plan")?
            }
        };
        let job = foreground_plan_effect::PlanQuestionJob {
            store: self.plan_file.clone(),
            session_id: self.session.id.clone(),
            plan: plan.clone(),
            question,
            id,
            cell: finalization.settlement.clone(),
        };
        staged.output.plan_question.take();
        finalization.plan_current = Some(plan);
        finalization.plan_submission_id = Some(id);
        Ok(Some(ForegroundAction::Effect(ForegroundJob::PlanQuestion(
            Box::new(job),
        ))))
    }

    fn apply_nonplan_question(
        &mut self,
        finalization: &mut ForegroundFinalization,
        interaction: &mut Exchange,
    ) -> Result<Option<ForegroundAction>> {
        let staged = finalization
            .staged
            .as_mut()
            .context("host completion is missing")?;
        if staged.mode == PromptMode::Plan
            || (staged.mode == PromptMode::PlanDiscussion && finalization.plan_mutations.is_some())
        {
            return Ok(None);
        }
        let Some(effect) = self.apply_owned_question_effect(interaction, staged)? else {
            return Ok(None);
        };
        finalization.nonplan_question_terminal = true;
        finalization.plan_submission_id = Some(effect.id);
        if effect.needs_publication {
            let mut delivery = self.prepare_provider_delivery(AppliedProviderEvent::None)?;
            delivery.events = effect.events;
            finalization.plan_submission_publication_pending = true;
            return Ok(Some(ForegroundAction::Effect(
                ForegroundJob::PlanTerminalPublication {
                    delivery,
                    cell: finalization.settlement.clone(),
                    id: effect.id,
                },
            )));
        }
        Ok(Some(self.finish_nonplan_question_effects(
            finalization,
            interaction,
        )?))
    }

    fn finish_nonplan_question_effects(
        &mut self,
        finalization: &mut ForegroundFinalization,
        interaction: &Exchange,
    ) -> Result<ForegroundAction> {
        self.schedule_remaining_host_effects(finalization, interaction)
    }

    /// Capture goal evidence outside the broker and retain its per-turn receipt.
    fn schedule_remaining_host_effects(
        &mut self,
        finalization: &mut ForegroundFinalization,
        interaction: &Exchange,
    ) -> Result<ForegroundAction> {
        use crate::provider::session_execution::ResultEffectAdmission;
        if finalization.goal_request_rejected {
            return self.finish_goal_effects(finalization);
        }
        let staged = finalization
            .staged
            .as_mut()
            .context("host completion is missing")?;
        if let Some(read_plan_id) = staged.output.plan_read.take() {
            anyhow::ensure!(
                self.current_plan_id()?.as_deref() == Some(read_plan_id.as_str()),
                "requested plan is not active"
            );
        }
        // Cancellation can settle an admitted turn before any result batch is
        // produced. Its dispatch permit is not evidence of task progress, and
        // cannot own a goal-effect receipt or reserve a continuation.
        if matches!(finalization.outcome, Err(ProviderError::Interrupted)) {
            return self.finish_goal_effects(finalization);
        }
        if matches!(finalization.outcome, Err(ProviderError::Cancelled))
            && staged
                .batches
                .as_ref()
                .is_none_or(|batches| batches.is_empty())
        {
            return self.finish_goal_effects(finalization);
        }
        // A configuration restart interrupts this turn and replays it after the change applies.
        // The interrupted attempt is not a model turn, so it neither spends the continuation
        // budget nor reserves a continuation of its own.
        if finalization.collection == Some(ForegroundCollection::Restart) {
            return self.finish_goal_effects(finalization);
        }
        let snapshot = self.questions.snapshot()?;
        let required_stop =
            snapshot.required_in_exchange(&interaction.id) && !self.question_discussion;
        let paused = self.requires_explicit_continuation(interaction)?
            || interaction.awaiting_input()
            || snapshot.required_pending()
            || required_stop
            || self.question_discussion;
        if required_stop
            && !self.requires_explicit_continuation(interaction)?
            && let Some(task) = self.task_controller.current()?
            && task.status() == crate::task::TaskStatus::Running
            && task.entry_accepted()
        {
            let turn = crate::task::TaskTurnId {
                exchange_ordinal: interaction.ordinal,
                turn_ordinal: interaction.turn.len(),
            };
            if task.kind() == crate::task::TaskKind::Implement {
                self.reserve_execution_continuation(turn)?;
            } else {
                self.task_controller.reserve_continuation(
                    &mut self.store,
                    &task.permit(),
                    turn,
                    crate::plan::task_step(forge_provider_api::forge::TaskStep::AnswersResolved),
                    crate::task::TaskContinuationNotice {
                        reason: "Continue after required questions are resolved".into(),
                        display: None,
                    },
                    self.clock.now_ms(),
                )?;
            }
        }
        if paused {
            if staged.output.goal_control.is_some()
                && !self.requires_explicit_continuation(interaction)?
            {
                finalization.goal_waiting_questions = true;
                return Ok(ForegroundAction::Wait);
            }
            return self.finish_goal_effects(finalization);
        }
        let (_, permit) = staged.output.goal_evidence();
        let Some(permit) = permit else {
            return self.finish_goal_effects(finalization);
        };
        // A durable terminal receipt repairs the in-memory ledger after a commit whose
        // acknowledgement was lost, even when completion already retired the task.
        if let Some(control) = &staged.output.goal_control {
            let id = interaction::goal_evidence_id(staged)?;
            match self
                .store
                .terminal_disposition(&self.session.id, &control.request_id)?
            {
                Some(crate::storage::TerminalDisposition::Committed { result }) => {
                    let (_, decision, goal): (
                        crate::task::GoalSnapshot,
                        crate::goal::ContinuationDecision,
                        crate::goal::GoalRecord,
                    ) = serde_json::from_value(result)?;
                    let continuing = matches!(
                        decision,
                        crate::goal::ContinuationDecision::Continue
                            | crate::goal::ContinuationDecision::RetryNoProgress
                    );
                    finalization.settlement.reconcile_terminal_effect(
                        id,
                        Some(crate::provider::session_execution::HostEffectOutput {
                            nodes: Vec::new(),
                            events: vec![self.event("goal_changed", serde_json::to_value(goal)?)?],
                            elicitation: None,
                            awaiting_input: false,
                            publication_drained: false,
                            plan_document: None,
                            continuing: Some(continuing),
                            plan_record: None,
                        }),
                    )?;
                    if !staged.expected_effects.contains(&id) {
                        staged.expected_effects.push(id);
                    }
                    let ResultEffectAdmission::Applied(output) =
                        finalization.settlement.begin_result_effect(id)?
                    else {
                        unreachable!("committed receipt restored the effect");
                    };
                    finalization.goal_continuing = continuing;
                    if output.publication_drained {
                        return self.finish_goal_effects(finalization);
                    }
                    let mut delivery =
                        self.prepare_provider_delivery(AppliedProviderEvent::None)?;
                    delivery.events = output.events;
                    finalization.plan_submission_publication_pending = true;
                    finalization.goal_terminal_pending = true;
                    return Ok(ForegroundAction::Effect(
                        ForegroundJob::PlanTerminalPublication {
                            delivery,
                            cell: finalization.settlement.clone(),
                            id,
                        },
                    ));
                }
                Some(crate::storage::TerminalDisposition::Pending) => {
                    finalization
                        .settlement
                        .reconcile_terminal_effect(id, None)?;
                }
                _ => {}
            }
        }
        let Some(task) = self.task_controller.current()? else {
            return self.finish_goal_effects(finalization);
        };
        if permit.validate_observation(Some(&task)).is_err() {
            return self.finish_goal_effects(finalization);
        }
        if task.kind() == crate::task::TaskKind::Plan {
            return self.finish_goal_effects(finalization);
        }
        let id = interaction::goal_evidence_id(staged)?;
        if !staged.expected_effects.contains(&id) {
            staged.expected_effects.push(id);
        }
        match finalization.settlement.begin_result_effect(id)? {
            ResultEffectAdmission::Applied(output) => {
                finalization.goal_continuing = output
                    .continuing
                    .context("goal receipt has no continuation outcome")?;
                if !output.publication_drained {
                    let mut delivery =
                        self.prepare_provider_delivery(AppliedProviderEvent::None)?;
                    delivery.events = output.events;
                    finalization.plan_submission_publication_pending = true;
                    finalization.goal_terminal_pending = true;
                    return Ok(ForegroundAction::Effect(
                        ForegroundJob::PlanTerminalPublication {
                            delivery,
                            cell: finalization.settlement.clone(),
                            id,
                        },
                    ));
                }
                self.finish_goal_effects(finalization)
            }
            ResultEffectAdmission::Apply(guard) => match &task.workflow {
                crate::task::WorkflowSnapshot::Goal { goal } => {
                    let previous_id = goal.observed_checkpoint.clone();
                    let previous = previous_id
                        .as_ref()
                        .map(|id| self.store.load_checkpoint(id))
                        .transpose()?
                        .flatten();
                    let job = foreground_goal_effect::GoalProgressJob {
                        capture: self.prepare_workspace_capture(),
                        unprotected_capture: self.prepare_workspace_capture(),
                        previous,
                        previous_id,
                        permit,
                        guard,
                    };
                    Ok(ForegroundAction::Effect(ForegroundJob::GoalProgress(
                        Box::new(job),
                    )))
                }
                crate::task::WorkflowSnapshot::Implement { .. } => {
                    if let Some(progress) = self.prepare_plan_progress(interaction)? {
                        let job = foreground_goal_effect::ExecutionProgressJob {
                            progress,
                            permit,
                            guard,
                        };
                        Ok(ForegroundAction::Effect(ForegroundJob::ExecutionProgress(
                            Box::new(job),
                        )))
                    } else {
                        self.commit_owned_execution_evidence(
                            finalization,
                            interaction,
                            permit,
                            guard,
                            None,
                        )
                    }
                }
                crate::task::WorkflowSnapshot::Plan { .. } => {
                    guard.cancel_definite()?;
                    self.finish_goal_effects(finalization)
                }
            },
        }
    }

    /// Commit Execute-plan progress and its goal evidence under the retained effect receipt.
    fn commit_owned_execution_evidence(
        &mut self,
        finalization: &mut ForegroundFinalization,
        interaction: &Exchange,
        permit: crate::task::TaskPermit,
        mut guard: crate::provider::session_execution::HostEffectGuard,
        progress: Option<execution_progress::PlanProgressResult>,
    ) -> Result<ForegroundAction> {
        use crate::provider::session_execution::HostEffectOutput;
        permit.validate_observation(self.task_controller.current()?.as_ref())?;
        let has_progress = progress.is_some();
        guard.begin_mutation();
        let changed = match progress {
            Some(progress) => match self.commit_plan_progress(progress) {
                Ok(changed) => changed,
                Err(error) => {
                    if error.is::<crate::task::StaleTask>()
                        || error.is::<crate::plan::WorkingDocumentChanged>()
                    {
                        guard.cancel_definite()?;
                    }
                    return Err(error);
                }
            },
            None => false,
        };
        let staged = finalization
            .staged
            .as_mut()
            .context("host completion is missing")?;
        staged.output.evidence.structured_complete = false;
        staged.output.evidence.tool_called = false;
        staged.output.evidence.workspace_changed = changed;
        let (evidence, evidence_permit) = staged.output.goal_evidence();
        let turn = crate::task::TaskTurnId {
            exchange_ordinal: interaction.ordinal,
            turn_ordinal: interaction.turn.len(),
        };
        let mut events = Vec::new();
        let continuing = match self.apply_goal_evidence_strict(
            evidence,
            evidence_permit,
            (turn, crate::timeline::TimelineOwner::exchange(interaction)),
            staged.output.goal_control.as_ref(),
            None,
            &mut events,
        ) {
            Ok(continuing) => continuing,
            Err(error) => {
                if !has_progress && error.is::<crate::task::StaleTask>() {
                    guard.cancel_definite()?;
                }
                return Err(error);
            }
        };
        let id = interaction::goal_evidence_id(staged)?;
        guard.commit_output(HostEffectOutput {
            nodes: Vec::new(),
            events: events.clone(),
            elicitation: None,
            awaiting_input: false,
            publication_drained: false,
            plan_document: None,
            continuing: Some(continuing),
            plan_record: None,
        })?;
        finalization.goal_continuing = continuing;
        let mut delivery = self.prepare_provider_delivery(AppliedProviderEvent::None)?;
        delivery.events = events;
        finalization.plan_submission_publication_pending = true;
        finalization.goal_terminal_pending = true;
        Ok(ForegroundAction::Effect(
            ForegroundJob::PlanTerminalPublication {
                delivery,
                cell: finalization.settlement.clone(),
                id,
            },
        ))
    }

    /// Resume deferred goal evidence only after required questions have resolved.
    pub(crate) fn resume_foreground_goal_after_question(
        &mut self,
        dispatch: &mut super::foreground_dispatch::TurnTransaction,
    ) -> Result<ForegroundAction> {
        let super::foreground_dispatch::TurnTransaction::Finalizing {
            transaction,
            admission,
        } = dispatch
        else {
            anyhow::bail!("goal evidence has no finalizing owner");
        };
        let finalization = transaction
            .finalization
            .as_mut()
            .context("finalization envelope is missing")?;
        anyhow::ensure!(
            finalization.goal_waiting_questions,
            "goal evidence is not waiting for questions"
        );
        if let Some(discussion) = admission.question_discussion.take() {
            self.finish_question_discussion(discussion)?;
        }
        if let Some(owner) = self
            .store
            .load_exchange_metadata(&transaction.state.interaction.id)?
        {
            transaction
                .state
                .interaction
                .set_elicitation(owner.elicitation().cloned());
            transaction
                .state
                .interaction
                .set_awaiting_input(owner.awaiting_input());
        }
        let snapshot = self.questions.snapshot()?;
        if snapshot.required_pending()
            || snapshot.required_in_exchange(&transaction.state.interaction.id)
            || transaction.state.interaction.awaiting_input()
            || self.question_discussion
        {
            transaction.question_enabled = true;
            return Ok(ForegroundAction::Wait);
        }
        finalization.goal_waiting_questions = false;
        self.schedule_remaining_host_effects(finalization, &transaction.state.interaction)
    }

    /// Apply captured workspace and goal evidence only to the still-current task owner.
    fn commit_owned_goal_progress(
        &mut self,
        finalization: &mut ForegroundFinalization,
        interaction: &Exchange,
        result: foreground_goal_effect::GoalProgressResult,
    ) -> Result<ForegroundAction> {
        use crate::provider::session_execution::HostEffectOutput;
        let foreground_goal_effect::GoalProgressResult {
            workspace,
            changed,
            previous_id,
            permit,
            mut guard,
        } = result;
        permit.validate_observation(self.task_controller.current()?.as_ref())?;
        guard.begin_mutation();
        let staged = finalization
            .staged
            .as_mut()
            .context("host completion is missing")?;
        staged.output.evidence.workspace_changed = changed;
        let (evidence, evidence_permit) = staged.output.goal_evidence();
        let turn = crate::task::TaskTurnId {
            exchange_ordinal: interaction.ordinal,
            turn_ordinal: interaction.turn.len(),
        };
        let mut events = Vec::new();
        let continuing = self.apply_goal_evidence_strict(
            evidence,
            evidence_permit,
            (turn, crate::timeline::TimelineOwner::exchange(interaction)),
            staged.output.goal_control.as_ref(),
            Some((&workspace, previous_id)),
            &mut events,
        )?;
        let id = interaction::goal_evidence_id(staged)?;
        guard.commit_output(HostEffectOutput {
            nodes: Vec::new(),
            events: events.clone(),
            elicitation: None,
            awaiting_input: false,
            publication_drained: false,
            plan_document: None,
            continuing: Some(continuing),
            plan_record: None,
        })?;
        finalization.goal_continuing = continuing;
        let mut delivery = self.prepare_provider_delivery(AppliedProviderEvent::None)?;
        delivery.events = events;
        finalization.plan_submission_publication_pending = true;
        finalization.goal_terminal_pending = true;
        Ok(ForegroundAction::Effect(
            ForegroundJob::PlanTerminalPublication {
                delivery,
                cell: finalization.settlement.clone(),
                id,
            },
        ))
    }

    fn finish_goal_effects(
        &mut self,
        finalization: &mut ForegroundFinalization,
    ) -> Result<ForegroundAction> {
        let staged = finalization
            .staged
            .as_ref()
            .context("host completion is missing")?;
        self.session.updated_at_ms = self.clock.now_ms();
        self.save_session()?;
        finalization
            .settlement
            .seal_effects(&staged.expected_effects)?;
        finalization.effects_applied()
    }

    /// Complete the plan submission branch after every mutation and its publication has settled.
    fn finish_plan_terminal_effects(
        &mut self,
        finalization: &mut ForegroundFinalization,
    ) -> Result<ForegroundAction> {
        let staged = finalization
            .staged
            .as_mut()
            .context("host completion is missing")?;
        let plan = finalization
            .plan_current
            .as_ref()
            .context("plan submission owner is missing")?;
        if let Some(read_plan_id) = staged.output.plan_read.take() {
            anyhow::ensure!(read_plan_id == plan.id, "requested plan is not active");
        }
        if staged.output.plan_question.is_some()
            || staged.output.question_answer.is_some()
            || staged.output.question_withdrawal.is_some()
            || staged.output.goal_control.is_some()
        {
            return Ok(ForegroundAction::Wait);
        }
        let task = self
            .task_controller
            .current()?
            .context("planning task disappeared")?;
        anyhow::ensure!(
            task.kind() == crate::task::TaskKind::Plan,
            "plan submission task changed"
        );
        self.session.updated_at_ms = self.clock.now_ms();
        self.save_session()?;
        finalization
            .settlement
            .seal_effects(&staged.expected_effects)?;
        finalization.effects_applied()
    }
}

#[cfg(test)]
mod cancellation_tests {
    use super::*;

    #[tokio::test]
    async fn indexed_mock_exchange_closes_after_interrupted_check_and_native_ack() -> Result<()> {
        use crate::{
            checks::{CheckRun, CheckState, ConfigSnapshot},
            provider::{mock_response::MockResponseCommand, session_execution::OwnerObservation},
            storage::test::{event_history, seed_event_turn_request},
        };
        use forge_provider_api::testing::{
            TestInputAcceptance, TestPromptScript, TestPromptTerminal,
        };

        let workspace = super::super::test::repository();
        let data = tempfile::tempdir()?;
        crate::checks::configure_fixture(workspace.path());
        let mut broker = HarnessBroker::initialize(serde_json::from_value(json!({
            "workspace": workspace.path(), "data_root": data.path(),
            "client_id": "indexed-check-owner", "provider": {"kind":"mock","command":[]}
        }))?)?;
        let id = broker.session.id.clone();
        broker.checkpoint = None;
        broker
            .provider
            .mock_response_control()
            .context("mock provider control")?
            .dispatch(
                &id,
                MockResponseCommand::Script {
                    script: TestPromptScript {
                        acceptance: TestInputAcceptance::BeforeResponse,
                        steps: Vec::new(),
                        terminal: TestPromptTerminal::Completed,
                    },
                },
            )
            .await?;

        let (publication, _updates) = publication::channel();
        let TurnTransaction::Admitting(mut admission) = broker.begin_foreground_dispatch(
            Request {
                id: 1,
                method: "session.prompt.submit".into(),
                params: json!({"text":"finish"}),
            },
            publication,
        )?
        else {
            anyhow::bail!("fixture did not admit a prompt");
        };
        let mut staged = broker.stage_foreground_interaction(
            "finish",
            PromptMode::Chat,
            Some(&ExchangeAdmission::chat("finish".into())),
            ProviderInput::from_user_text("finish"),
        )?;
        broker.begin_exchange_runtime(&mut staged.exchange, broker.clock.now_ms())?;
        let engine = broker
            .execution_registry()
            .owner(crate::provider::ThreadOwner::root(&id))
            .await?;
        let mut transaction = broker.construct_foreground_transaction(&mut Some(staged), engine)?;

        let exchange_id = transaction.state.interaction.id.clone();
        if !broker.store.uses_event_history() {
            let mut store = event_history(data.path())?;
            store.save_session(&broker.session)?;
            store.lock_session(&id, &broker.client_id)?;
            store.save_event_exchange_opening(&transaction.state.interaction)?;
            seed_event_turn_request(&store, &transaction.state.scope, 1)?;
            broker.store = store;
        }
        let mut check: CheckRun = serde_json::from_value(json!({
            "id":"explicit-run", "owner":{"kind":"exchange","session_id":id,"exchange_id":exchange_id,"node_count":0},
            "revision":0, "shell":"system", "workspace":workspace.path(), "environment_digest":"fixture",
            "started_at_ms":2, "state":"running", "progress":crate::plan::execution::SemanticProgress::default(),
            "workspace_digest":{}, "commands":[],
            "context":{"automatic":false,"trigger":"Explicit project checks","snapshot":ConfigSnapshot::load(workspace.path())?,
                "overrides":{},"task_overrides":{},"changed_files":[]}
        }))?;
        assert!(broker.store.event_check_write(&check, None)?);

        let attempt = transaction
            .native
            .pending_submission
            .take()
            .context("no native submission")?
            .await?;
        let ProviderAttempt::Ready(outcome) = attempt else {
            anyhow::bail!("mock attempt was stale");
        };
        let outcome = (*outcome)?;
        broker.collect_foreground_observations(&mut transaction)?;
        while let Some(observation) = transaction.pending_session_observations.pop_front() {
            if matches!(&observation, OwnerObservation::Event(crate::provider::HarnessEvent::Native { event, .. })
                if matches!(event.as_ref(), forge_provider_api::ProviderEvent::Turn { .. }))
            {
                broker
                    .apply_foreground_observation(&mut transaction, observation)?
                    .deliver()
                    .await?;
            }
        }
        assert!(
            transaction
                .state
                .interaction
                .turn
                .last()
                .is_some_and(|turn| turn.completed().is_some())
        );
        transaction.settlement.seal_effects(&[])?;
        let mut finalization = ForegroundFinalization::new(
            admission.take_submission()?,
            PromptMode::Chat,
            Vec::new(),
            Ok(outcome),
            transaction.settlement.clone(),
            None,
            None,
        );
        finalization.phase = FinalizationPhase::AwaitingPublication;
        finalization.effects_delivered(
            &mut broker,
            transaction.state.runtime.as_mut().context("no runtime")?,
            &mut transaction.state.interaction,
            crate::exchange::ExchangeOutcome::Complete,
        )?;
        assert!(finalization.take_check_request());
        let reopened = event_history(data.path())?;
        assert_eq!(
            reopened
                .load_exchange(&exchange_id)?
                .context("missing exchange")?
                .state(),
            ExchangeState::Finalizing
        );
        check.state = CheckState::Interrupted;
        check.completed_at_ms = Some(3);
        broker.store.event_check_write(&check, None)?;
        assert_eq!(
            reopened
                .load_exchange(&exchange_id)?
                .context("missing exchange")?
                .state(),
            ExchangeState::Finalizing
        );

        finalization.set_collection(ForegroundCollection::Cancel(
            crate::exchange::command::CancelledInputPolicy::Retain,
        ));
        transaction.finalization = Some(finalization);
        let action = broker.prepare_foreground_final_checks(&mut transaction, &mut admission)?;
        let mut dispatch = TurnTransaction::Finalizing {
            transaction: Box::new(transaction),
            admission,
        };
        let ForegroundAction::Effect(ForegroundJob::FinalResponsePublication(publication)) = action
        else {
            anyhow::bail!("check interruption did not prepare final publication");
        };
        let events = publication.deliver().await?;
        broker.step_foreground(
            &mut dispatch,
            ForegroundSignal::FinalResponsePublished(Ok(events)),
        )?;
        let ForegroundAction::Effect(commit @ ForegroundJob::SettlementCommit { .. }) =
            broker.step_foreground(&mut dispatch, ForegroundSignal::PublicationDrained)?
        else {
            anyhow::bail!("final publication did not request native settlement");
        };
        assert_eq!(
            reopened
                .load_exchange(&exchange_id)?
                .context("missing exchange")?
                .state(),
            ExchangeState::Finalizing
        );
        let acknowledged = commit.run().await?;
        assert!(matches!(
            &acknowledged,
            ForegroundSignal::SettlementCommitted(Ok(()))
        ));
        assert_eq!(
            reopened
                .load_exchange(&exchange_id)?
                .context("missing exchange")?
                .state(),
            ExchangeState::Finalizing
        );
        assert!(matches!(
            broker.step_foreground(&mut dispatch, acknowledged)?,
            ForegroundAction::Finish
        ));
        drop(reopened);
        let reopened = event_history(data.path())?;
        assert_eq!(
            reopened
                .load_exchange(&exchange_id)?
                .context("missing exchange")?
                .state(),
            ExchangeState::Cancelled
        );
        assert_eq!(
            reopened
                .event_check_history(&id)?
                .context("no indexed checks")?[0]
                .state,
            CheckState::Interrupted
        );
        Ok(())
    }

    /// Build a finalizing mock-provider foreground without starting any native work.
    async fn finalizing_fixture() -> Result<(
        HarnessBroker,
        ForegroundTransaction,
        Box<super::super::foreground_dispatch::ForegroundAdmission>,
        tempfile::TempDir,
        tempfile::TempDir,
    )> {
        let workspace = super::super::test::repository();
        let data = tempfile::tempdir()?;
        let mut broker =
            super::super::test::planning_question_broker(workspace.path(), data.path(), false);
        broker.checkpoint = None;
        let (publication, _updates) = publication::channel();
        let TurnTransaction::Admitting(admission) = broker.begin_foreground_dispatch(
            Request {
                id: 1,
                method: "session.prompt.submit".into(),
                params: json!({"text":"finish"}),
            },
            publication,
        )?
        else {
            anyhow::bail!("fixture did not admit a prompt")
        };
        let mut staged = broker.stage_foreground_interaction(
            "finish",
            PromptMode::Chat,
            Some(&ExchangeAdmission::chat("finish".into())),
            ProviderInput::from_user_text("finish"),
        )?;
        broker.begin_exchange_runtime(&mut staged.exchange, broker.clock.now_ms())?;
        let engine = broker
            .execution_registry()
            .owner(crate::provider::ThreadOwner::root(&broker.session.id))
            .await?;
        let transaction = broker.construct_foreground_transaction(&mut Some(staged), engine)?;
        Ok((broker, transaction, admission, workspace, data))
    }

    /// An acknowledged start publication cannot launch compaction after cancellation.
    #[tokio::test]
    async fn cancelled_compaction_publication_advances_without_starting_work() -> Result<()> {
        let (mut broker, mut transaction, mut admission, _workspace, _data) =
            finalizing_fixture().await?;
        let mut finalization = ForegroundFinalization::new(
            admission.take_submission()?,
            PromptMode::Chat,
            Vec::new(),
            Ok(ProviderCompletion::default()),
            transaction.settlement.clone(),
            None,
            Some(ForegroundCollection::Cancel(
                crate::exchange::command::CancelledInputPolicy::Retain,
            )),
        );
        finalization.phase = FinalizationPhase::AutoCompactionStart;
        finalization.check_result = Some((Value::Null, Vec::new()));
        broker.capability.native_compact = true;
        broker.session.provider_session_id = Some("fixture-history".into());
        let (job, _) = broker.prepare_owned_compaction(
            compaction::CompactionProvenance::Automatic {
                turn_id: "fixture-turn".into(),
            },
            None,
        )?;
        finalization.auto_compaction_job = Some(job);
        transaction.finalization = Some(finalization);
        let mut dispatch = TurnTransaction::Finalizing {
            transaction: Box::new(transaction),
            admission,
        };
        let action = broker.step_foreground(
            &mut dispatch,
            ForegroundSignal::AutoCompactionPublished(Ok(Vec::new())),
        )?;
        assert!(
            matches!(
                action,
                ForegroundAction::Effect(ForegroundJob::AutoCompactionPublication(_))
            ),
            "cancelled compaction started work instead of publishing retirement"
        );
        let action = broker.step_foreground(
            &mut dispatch,
            ForegroundSignal::AutoCompactionPublished(Ok(Vec::new())),
        )?;
        assert!(
            matches!(
                action,
                ForegroundAction::Effect(ForegroundJob::FinalResponsePublication(_))
            ),
            "cancelled compaction did not advance to response publication"
        );
        Ok(())
    }

    /// A late clarification publication cannot restart collected work.
    #[tokio::test]
    async fn cancelled_clarification_publication_never_restarts_native_work() -> Result<()> {
        cancelled_continuation(FinalizationPhase::ClarificationPublication).await
    }

    /// A late repair publication cannot restart collected work.
    #[tokio::test]
    async fn cancelled_repair_publication_never_restarts_native_work() -> Result<()> {
        cancelled_continuation(FinalizationPhase::CheckRepairPublication).await
    }

    /// A late stale-context continuation cannot restart collected work.
    #[tokio::test]
    async fn cancelled_stale_continuation_never_restarts_native_work() -> Result<()> {
        cancelled_continuation(FinalizationPhase::ResumeStale).await
    }

    /// Drive one publication race directly through its retained finalization state.
    async fn cancelled_continuation(phase: FinalizationPhase) -> Result<()> {
        let (mut broker, mut transaction, mut admission, _workspace, _data) =
            finalizing_fixture().await?;
        let mut finalization = ForegroundFinalization::new(
            admission.take_submission()?,
            PromptMode::Chat,
            Vec::new(),
            Ok(ProviderCompletion::default()),
            transaction.settlement.clone(),
            None,
            Some(ForegroundCollection::Cancel(
                crate::exchange::command::CancelledInputPolicy::Retain,
            )),
        );
        finalization.phase = phase;
        transaction.finalization = Some(finalization);
        let mut dispatch = TurnTransaction::Finalizing {
            transaction: Box::new(transaction),
            admission,
        };
        let signal = match phase {
            FinalizationPhase::ClarificationPublication => {
                ForegroundSignal::ClarificationPublished(Ok(Vec::new()))
            }
            FinalizationPhase::CheckRepairPublication => {
                ForegroundSignal::CheckRepairPublished(Ok(Vec::new()))
            }
            FinalizationPhase::ResumeStale => ForegroundSignal::FinalizeCheckContinuationRequested,
            _ => unreachable!(),
        };
        assert!(matches!(
            broker.step_foreground(&mut dispatch, signal)?,
            ForegroundAction::Wait
        ));
        let TurnTransaction::Finalizing { transaction, .. } = dispatch else {
            anyhow::bail!("cancelled continuation restarted native execution");
        };
        let finalization = transaction.finalization.as_ref().unwrap();
        assert!(finalization.phase == FinalizationPhase::Effects);
        assert!(matches!(
            finalization.outcome,
            Err(ProviderError::Cancelled)
        ));
        assert!(!transaction.native.has_dispatched_task());
        Ok(())
    }
}
