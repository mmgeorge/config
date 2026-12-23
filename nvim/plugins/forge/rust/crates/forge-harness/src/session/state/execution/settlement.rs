use crate::session::state::*;

/// Retain the host request and its settlement authority until acknowledgment.
pub(crate) struct ForegroundFinalization {
    pub(crate) submission: Option<PromptSubmission>,
    pub(crate) mode: PromptMode,
    pub(crate) events: Vec<SessionEvent>,
    pub(crate) outcome: Result<ProviderCompletion, ProviderError>,
    pub(crate) settlement: Arc<crate::session::provider::session_execution::SettlementCell>,
    question_override: Option<ProviderCompletion>,
    pub(crate) staged: Option<Box<interaction::StagedHostCompletion>>,
    pub(crate) plan_mutations: Option<execution::plan_effect::PlanMutationQueue>,
    plan_current: Option<PlanRecord>,
    plan_submission_id: Option<crate::session::provider::session_execution::HostEffectId>,
    pub(crate) plan_submission_publication_pending: bool,
    nonplan_question_terminal: bool,
    goal_terminal_pending: bool,
    goal_request_rejected: bool,
    pub(crate) goal_waiting_questions: bool,
    checks: Option<check_admission::AutomaticCheckTransaction>,
    closing_checkpoint: Option<checkpoint_settlement::FinalCheckpointResult>,
    closing_outcome: Option<crate::session::ExchangeOutcome>,
    waiting_for_deliverables: bool,
    check_result: Option<(CommandReply, Vec<SessionEvent>)>,
    auto_compaction_job: Option<compaction::CompactionJob>,
    pub(crate) prepared_response: Option<PreparedResponse>,
    pub(crate) pending_check_action: Option<check_admission::AutomaticCheckAction>,
    check_continuation_requested: bool,
    pub(crate) clarification_request: Option<ProviderRequest>,
    repair_request: Option<ProviderRequest>,
    repair_active: bool,
    exchange_event_published: bool,
    exchange_event_staged: bool,
    admission_postprocessed: bool,
    planning_observed_turn: Option<crate::session::tasks::TaskTurnId>,
    needs_host_revalidation: bool,
    pending_stale_continuation: Option<(
        ProviderRequest,
        Option<crate::session::provider::SteerCommand>,
        crate::session::provider::retry::RetryState,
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
    WaitingBackgroundTerminal,
    InitialCheckpoint,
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
        crate::error::ensure!(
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
        crate::error::ensure!(
            self.phase == FinalizationPhase::EffectsRequested,
            "host effects are not pending"
        );
        self.phase = FinalizationPhase::AwaitingPublication;
        Ok(ForegroundAction::WaitForPublicationDrain)
    }

    /// Continue publication when the last terminal exits or collection takes over.
    pub(super) fn take_background_close(&mut self, exchange: &Exchange) -> bool {
        if self.phase != FinalizationPhase::WaitingBackgroundTerminal
            || (self.collection.is_none() && running_background_terminal(exchange))
        {
            return false;
        }
        self.phase = FinalizationPhase::AwaitingPublication;
        true
    }
    /// Create a heap-owned envelope retained across host settlement phases.
    pub(crate) fn new(
        submission: PromptSubmission,
        mode: PromptMode,
        events: Vec<SessionEvent>,
        outcome: Result<ProviderCompletion, ProviderError>,
        settlement: Arc<crate::session::provider::session_execution::SettlementCell>,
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
            goal_request_rejected: false,
            goal_waiting_questions: false,
            checks: None,
            closing_checkpoint: None,
            closing_outcome: None,
            waiting_for_deliverables: false,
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
        session_state: &mut SessionState,
        runtime: &mut ExchangeRuntime,
        exchange: &mut Exchange,
        outcome: crate::session::ExchangeOutcome,
        delivered_question_replies: &[forge_provider_api::QuestionReply],
    ) -> Result<ForegroundAction> {
        crate::error::ensure!(
            self.phase == FinalizationPhase::AwaitingPublication,
            "host publication is not pending"
        );
        self.settlement.validate_effects_settled()?;
        self.events
            .extend(session_state.retire_foreground_observations(&exchange.id)?);
        if outcome == crate::session::ExchangeOutcome::Interrupted
            && session_state.provider_runtime.provider.session_lost()
        {
            session_state.retire_stopped_questions(Some(&exchange.id))?;
            exchange.settle_running_turns(outcome, session_state.clock.now_ms())?;
            let (_, events) = session_state.owner_cancel_local(None)?;
            self.events.extend(events);
        }
        if outcome == crate::session::ExchangeOutcome::Cancelled
            && self.collection == Some(ForegroundCollection::Restart)
        {
            if runtime.checkpoint.is_some() {
                self.phase = FinalizationPhase::InitialCheckpoint;
                return Ok(ForegroundAction::Wait);
            }
            return self.settle_collected_restart(session_state, exchange);
        }
        if outcome == crate::session::ExchangeOutcome::Cancelled {
            if matches!(self.collection, Some(ForegroundCollection::Cancel(_))) {
                session_state.interrupt_chat_questions(&exchange.id)?;
            } else {
                session_state.retire_stopped_questions(Some(&exchange.id))?;
            }
        } else if outcome == crate::session::ExchangeOutcome::Complete
            && session_state
                .questions
                .has_required_exchange_work(&exchange.id, delivered_question_replies)?
        {
            // A detached answer can arrive before the native turn releases its required question.
            exchange.set_awaiting_input(true);
            {
                let patch = session_state.present_clock_stop(exchange)?;
                if !patch.is_empty() {
                    self.events.push(session_state.event(
                        forge_protocol::contract::SessionEventName::DocumentChanged,
                        patch.notification(),
                    )?);
                }
            }
        }
        if exchange.awaiting_input() && outcome != crate::session::ExchangeOutcome::Cancelled {
            self.phase = FinalizationPhase::Checks;
            return Ok(ForegroundAction::Wait);
        }
        if exchange.state() == ExchangeState::Running
            && outcome == crate::session::ExchangeOutcome::Complete
            && self.collection.is_none()
            && session_state.exchange_has_outstanding_deliverables(&exchange.id)?
        {
            // The open exchange owns delivery while the completed turn releases execution.
            let patch = session_state.present_clock_stop(exchange)?;
            if !patch.is_empty() {
                self.events.push(session_state.event(
                    forge_protocol::contract::SessionEventName::DocumentChanged,
                    patch.notification(),
                )?);
            }
            self.waiting_for_deliverables = true;
            self.phase = FinalizationPhase::Checks;
            return Ok(ForegroundAction::Wait);
        }
        crate::error::ensure!(
            runtime.exchange_id == exchange.id,
            "checkpoint runtime crosses exchange ownership"
        );

        if matches!(
            outcome,
            crate::session::ExchangeOutcome::Complete | crate::session::ExchangeOutcome::Unknown
        ) && self.collection.is_none()
            && running_background_terminal(exchange)
        {
            self.phase = FinalizationPhase::WaitingBackgroundTerminal;
            return Ok(ForegroundAction::Wait);
        }

        {
            self.closing_outcome = Some(outcome);
        }
        // A cancelled continuation can change the final outcome without replacing the
        // original finalization event that authorized the repair.
        if exchange.state() != ExchangeState::Finalizing
            || !matches!(
                outcome,
                crate::session::ExchangeOutcome::Cancelled
                    | crate::session::ExchangeOutcome::Interrupted
            )
        {
            exchange.begin_finalization(outcome, session_state.clock.now_ms())?;
        }
        if outcome == crate::session::ExchangeOutcome::Cancelled && runtime.tools_blocked() {
            runtime
                .tool_gate
                .as_ref()
                .context("blocked checkpoint gate is missing")?
                .complete(Err(
                    crate::session::checkpoints::CheckpointGateError::OwnerEnded,
                ));
            runtime.checkpoint.take();
            exchange.finalization_error = None;
            self.phase = FinalizationPhase::Checks;
            return Ok(ForegroundAction::Wait);
        }
        if runtime.checkpoint.is_some() {
            self.phase = FinalizationPhase::InitialCheckpoint;
            return Ok(ForegroundAction::Wait);
        }
        self.prepare_checkpoint(session_state, exchange)
    }

    /// Commit the completed initial barrier before starting final capture.
    pub(crate) fn initial_checkpoint_completed(
        &mut self,
        session_state: &mut SessionState,
        runtime: &mut ExchangeRuntime,
        exchange: &mut Exchange,
        result: Result<crate::session::checkpoints::CheckpointRecord>,
    ) -> Result<ForegroundAction> {
        // Baseline capture races native completion and host publication. Consume its
        // result immediately even when finalization has not reached its waiting phase.
        let waiting = self.phase == FinalizationPhase::InitialCheckpoint;
        session_state.finish_initial_checkpoint(runtime, exchange, result)?;
        if !waiting {
            return Ok(ForegroundAction::Wait);
        }
        if matches!(self.outcome, Err(ProviderError::Cancelled))
            && self.collection == Some(ForegroundCollection::Restart)
        {
            return self.settle_collected_restart(session_state, exchange);
        }
        self.prepare_checkpoint(session_state, exchange)
    }

    /// Keep the original checkpoint and exchange open for the configuration continuation.
    fn settle_collected_restart(
        &mut self,
        session_state: &mut SessionState,
        exchange: &mut Exchange,
    ) -> Result<ForegroundAction> {
        let now_ms = session_state.clock.now_ms();
        let previous_clock = exchange.clock;
        exchange.pause_for_restart(now_ms)?;
        {
            session_state
                .store
                .save_event_restart_pause(exchange, previous_clock, now_ms)?;
        }
        if let Some(replaced) = exchange.turn.len().checked_sub(1) {
            exchange.retire_responses_through(replaced);
            let patch = session_state.reconcile_committed_live_interaction(exchange)?;
            if !patch.is_empty() {
                self.events.push(session_state.event(
                    forge_protocol::contract::SessionEventName::DocumentChanged,
                    patch.notification(),
                )?);
            }
        }
        session_state.save_session_completion_metadata()?;
        self.phase = FinalizationPhase::Checks;
        Ok(ForegroundAction::Wait)
    }

    fn prepare_checkpoint(
        &mut self,
        session_state: &mut SessionState,
        exchange: &mut Exchange,
    ) -> Result<ForegroundAction> {
        exchange
            .finalization_outcome()
            .context("exchange has no finalization outcome")?;
        if session_state.checkpoint.is_none() {
            let mut changes = crate::session::ProviderDiffBuilder::default();
            changes.record(exchange);
            exchange.attributed_diff_text = changes.finish();
            exchange.attributed_matches_checkpoint = false;
        }
        self.phase = FinalizationPhase::Checks;
        Ok(ForegroundAction::Wait)
    }

    pub(crate) fn checkpoint_completed(
        &mut self,
        session_state: &mut SessionState,
        exchange: &mut Exchange,
        result: Result<checkpoint_settlement::FinalCheckpointResult>,
    ) -> Result<ForegroundAction> {
        use checkpoint_settlement::FinalCheckpointCommit;

        crate::error::ensure!(
            self.phase == FinalizationPhase::SettlementCheckpoint,
            "unexpected final checkpoint"
        );
        let unavailable = match result {
            Ok(capture) => {
                self.closing_checkpoint =
                    session_state.stage_final_checkpoint(exchange, capture)?;
                self.closing_checkpoint
                    .is_none()
                    .then_some(FinalCheckpointCommit::Stale)
            }
            Err(error) => Some(FinalCheckpointCommit::Unavailable(
                crate::session::state::display_error_chain(&error),
            )),
        };
        if let Some(reason) = unavailable.and_then(FinalCheckpointCommit::unavailable_reason) {
            exchange.finalization_error = Some(reason);
        }
        self.phase = FinalizationPhase::FinalDrain;
        Ok(ForegroundAction::Wait)
    }

    /// Advance after the automatic-check transaction and its publication finish.
    pub(crate) fn checks_delivered(&mut self) -> Result<ForegroundAction> {
        crate::error::ensure!(
            self.phase == FinalizationPhase::FinalDrain,
            "final publication has not drained"
        );
        self.commit()
    }
    fn commit(&mut self) -> Result<ForegroundAction> {
        self.settlement.validate_effects_settled()?;
        crate::error::ensure!(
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
        engine: Arc<crate::session::provider::session_execution::ThreadExecution>,
        scope: crate::session::provider::InvocationScope,
        result: Result<(), crate::session::provider::session_execution::SettlementError>,
    ) -> Result<ForegroundAction> {
        use crate::session::provider::session_execution::SettlementError;
        crate::error::ensure!(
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
        mut checkout: crate::session::provider::session_execution::SettlementCheckout,
        ready: Result<crate::session::provider::session_execution::NativeReady, ProviderError>,
    ) -> Result<()> {
        crate::error::ensure!(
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
        self.goal_waiting_questions = false;
        self.checks = None;
        self.closing_checkpoint = None;
        self.closing_outcome = None;
        self.waiting_for_deliverables = false;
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

fn unknown_outcome_warning(exchange: &Exchange) -> Result<Option<SessionEvent>> {
    let message = if exchange.state() == ExchangeState::Unknown {
        "The provider finished the turn without a confirmed outcome."
    } else if exchange
        .tools()
        .any(|(_, tool)| tool.state() == forge_exchange::turn::ToolState::Unknown)
    {
        "The provider finished one or more tools without confirmed outcomes."
    } else {
        return Ok(None);
    };
    let diagnostic = publication::DiagnosticView {
        kind: forge_provider_api::ProviderFailureKind::Unknown,
        message: forge_provider_api::SanitizedMessage::new(message)
            .expect("static diagnostic is nonempty"),
        severity: publication::DiagnosticSeverity::Warning,
        scope: forge_provider_api::EventScope::Binding {
            thread_id: forge_provider_api::ThreadId::from(
                crate::session::provider::ThreadOwner::root(&exchange.session_id),
            ),
        },
        native_scope: forge_provider_api::WarningScope::Provider,
    };
    Ok(Some(publication::encode_session_event(
        &exchange.session_id,
        &publication::SessionUpdate::Diagnostic { diagnostic },
    )?))
}

fn running_background_terminal(exchange: &Exchange) -> bool {
    exchange.has_running_background_terminals()
}

impl SessionState {
    /// Preserve a definite failed native result independently from its recorded terminal intent.
    pub(super) fn reject_terminal_requests(
        &mut self,
        transaction: &ForegroundTransaction,
        reason: &str,
    ) -> Result<()> {
        self.review_approval_reject(&transaction.state.interaction.record().id, reason)?;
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

    pub(crate) fn stale_continuation_waits_for_question(&self, dispatch: &TurnTransaction) -> bool {
        matches!(dispatch, TurnTransaction::Finalizing { transaction, .. }
            if transaction.finalization.as_ref().is_some_and(|finalization| finalization.phase == FinalizationPhase::WaitingStaleQuestion))
    }

    pub(crate) fn resume_stale_after_question(
        &mut self,
        dispatch: &mut TurnTransaction,
    ) -> Result<ForegroundAction> {
        let TurnTransaction::Finalizing { transaction, .. } = dispatch else {
            crate::error::bail!("stale continuation question has no finalizing owner");
        };
        if self
            .questions
            .snapshot()?
            .required_in_exchange(&transaction.state.interaction.record().id)
        {
            return Ok(ForegroundAction::Wait);
        }
        if let Some(owner) =
            self.retained_settlement_exchange(&transaction.state.interaction.record().id)?
        {
            transaction.state.interaction.restore_question_state(&owner);
        }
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
        command: Option<crate::session::provider::SteerCommand>,
        retry: crate::session::provider::retry::RetryState,
    ) -> Result<ForegroundAction> {
        let TurnTransaction::Running {
            transaction,
            admission,
        } = dispatch
        else {
            crate::error::bail!("stale continuation has no running owner");
        };
        crate::error::ensure!(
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
        dispatch: &mut TurnTransaction,
        signal: ForegroundSignal,
    ) -> Result<ForegroundAction> {
        let TurnTransaction::Finalizing {
            transaction,
            admission,
        } = dispatch
        else {
            crate::error::bail!("foreground dispatch is not finalizing");
        };
        let finalization = transaction
            .finalization
            .as_mut()
            .context("finalization envelope is missing")?;
        match signal {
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
                        transaction.state.interaction.record(),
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
                let events = transaction.state.interaction.commit_plan_question(
                    self,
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
                let submission = transaction.state.interaction.commit_plan_submission(
                    self,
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
                crate::error::ensure!(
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
                        transaction.state.interaction.record(),
                    )
                } else {
                    self.finish_plan_terminal_effects(finalization)
                }
            }
            ForegroundSignal::GoalProgressCompleted(result) => self.commit_owned_goal_progress(
                finalization,
                transaction.state.interaction.record(),
                (*result)?,
            ),
            ForegroundSignal::ExecutionProgressCompleted(result) => {
                let execution::goal_effect::ExecutionProgressResult {
                    progress,
                    permit,
                    guard,
                } = (*result)?;
                self.commit_owned_execution_evidence(
                    finalization,
                    transaction.state.interaction.record(),
                    permit,
                    guard,
                    Some(progress),
                )
            }
            ForegroundSignal::PublicationDrained => {
                self.complete_foreground_publication(transaction, admission)
            }
            ForegroundSignal::ClarificationPublished(result) => {
                crate::error::ensure!(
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
                        crate::session::tasks::WorkflowSnapshot::Implement { execution } => {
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
                    store: self.submission_store.clone(),
                    continuation: None,
                    settlement: transaction.settlement.clone(),
                    retry: Default::default(),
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
                        .required_in_exchange(&transaction.state.interaction.record().id)
                    {
                        finalization.phase = FinalizationPhase::WaitingStaleQuestion;
                        transaction.question_enabled = true;
                        return Ok(ForegroundAction::Wait);
                    }
                    let (request, command, retry) = finalization
                        .pending_stale_continuation
                        .take()
                        .context("stale continuation input is missing")?;
                    crate::error::ensure!(
                        transaction.state.interaction.record().state() != ExchangeState::Complete,
                        "stale continuation cannot reopen a completed exchange"
                    );
                    transaction.request = request.clone();
                    let submission = ProviderSubmission {
                        request,
                        engine: transaction.engine.clone(),
                        sink: transaction.provider_event_sink.clone(),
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
                        let interaction = transaction.state.interaction.record();
                        crate::error::ensure!(
                            interaction.state() == ExchangeState::Finalizing
                                && interaction.check_owner.as_deref()
                                    == Some(change_owner.as_str()),
                            "automatic repair owner changed"
                        );
                        let checks = finalization
                            .checks
                            .as_mut()
                            .context("automatic repair transaction is missing")?;
                        self.record_automatic_repair_exchange(checks, interaction, &change_owner)?;
                        {
                            finalization.closing_checkpoint = None;
                        }
                        let request = self.refresh_owned_continuation_request(
                            &transaction.request,
                            ProviderInput::kind(forge_provider_api::forge::TurnKind::CheckRepair {
                                repair: prompt,
                            }),
                            PromptMode::Chat,
                        )?;
                        let applied = AppliedProviderEvent::Timeline(
                            self.reconcile_committed_live_interaction(interaction)?
                                .into_change(),
                        );
                        let delivery = self.prepare_provider_delivery(applied)?;
                        finalization.repair_request = Some(request);
                        finalization.phase = FinalizationPhase::CheckRepairPublication;
                        Ok(ForegroundAction::Effect(
                            ForegroundJob::CheckRepairPublication(delivery),
                        ))
                    }
                    _ => crate::error::bail!("unexpected automatic check continuation"),
                }
            }
            ForegroundSignal::CheckRepairPublished(result) => {
                crate::error::ensure!(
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
                    store: self.submission_store.clone(),
                    continuation: None,
                    settlement: transaction.settlement.clone(),
                    retry: Default::default(),
                };
                transaction.native.restart(submission.run())?;
                transaction.native_open = true;
                transaction.question_enabled = true;
                finalization.repair_active = true;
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
                Ok(ForegroundAction::Wait)
            }
            ForegroundSignal::AutomaticCheckRefreshed(result) => {
                let checks = finalization
                    .checks
                    .as_mut()
                    .context("automatic check transaction is missing")?;
                let action = if finalization.collection.is_some() {
                    check_admission::AutomaticCheckAction::Finish(
                        self.take_automatic_check_result(checks),
                    )
                } else {
                    self.apply_automatic_check_refresh(
                        checks,
                        transaction.state.interaction.record(),
                        (*result)?,
                    )?
                };
                self.apply_final_check_action(finalization, admission.request.id, action)
            }
            ForegroundSignal::AutomaticCheckCompleted(result) => {
                let checks = finalization
                    .checks
                    .as_mut()
                    .context("automatic check transaction is missing")?;
                let action = if finalization.collection.is_some() {
                    check_admission::AutomaticCheckAction::Finish(
                        self.take_automatic_check_result(checks),
                    )
                } else {
                    self.apply_automatic_check_result(
                        checks,
                        transaction.state.interaction.record(),
                        (*result)?,
                    )?
                };
                self.apply_final_check_action(finalization, admission.request.id, action)
            }
            ForegroundSignal::FinalResponsePublished(result, pinned_diff) => {
                admission.events.extend(result?);
                if let Some(pinned) = pinned_diff {
                    self.store.stage_diff_revisions(pinned);
                }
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
                    _ => crate::error::bail!("unexpected final response publication"),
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
                    _ => crate::error::bail!("unexpected automatic compaction publication"),
                }
            }
            ForegroundSignal::CompactionCompleted(result) => {
                crate::error::ensure!(
                    finalization.phase == FinalizationPhase::AutoCompactionRunning,
                    "automatic compaction is not running"
                );
                let (delivery, error, provenance) = self.commit_owned_compaction(*result)?;
                crate::error::ensure!(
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
                        forge_protocol::contract::SessionEventName::BackgroundError,
                        FailureTrace {
                            error: format!(
                                "Automatic compaction failed: {}",
                                crate::session::state::display_error_chain(&error)
                            ),
                        },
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
                transaction.state.interaction.initial_checkpoint_completed(
                    self,
                    finalization,
                    runtime,
                    result,
                )
            }
            ForegroundSignal::FinalCheckpoint(result) => {
                let action = transaction.state.interaction.checkpoint_completed(
                    self,
                    finalization,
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
                    Err(crate::session::provider::session_execution::SettlementError::Stale) => {
                        "stale"
                    }
                    Err(
                        crate::session::provider::session_execution::SettlementError::Unavailable,
                    ) => "unavailable",
                    Err(
                        crate::session::provider::session_execution::SettlementError::Provider(_),
                    ) => "provider_failed",
                };
                tracing::debug!(native_outcome, "native settlement completed");
                let action = finalization.settlement_committed(
                    transaction.engine.clone(),
                    transaction.state.scope.clone(),
                    result,
                )?;
                if !finalization.is_complete() {
                    return Ok(action);
                }
                let interaction = &mut transaction.state.interaction;
                let closed_indexed_root = interaction.record().state() == ExchangeState::Finalizing;
                if closed_indexed_root {
                    let outcome = if matches!(
                        finalization.collection,
                        Some(ForegroundCollection::Cancel(_))
                    ) {
                        crate::session::ExchangeOutcome::Cancelled
                    } else {
                        finalization
                            .closing_outcome
                            .context("missing admitted close outcome")?
                    };
                    let phase = if let Some(pending) = transaction.pending_execution_phase.as_ref()
                    {
                        if outcome == crate::session::ExchangeOutcome::Complete
                            && crate::session::tasks::latest_turn_completed_normally(
                                interaction.record(),
                            )
                            && !self.requires_explicit_continuation(interaction.record())?
                        {
                            match self.phase_completion_prepare(pending, interaction.record()) {
                                Ok(phase) => Some(phase),
                                Err(error) => {
                                    let reason = error.to_string();
                                    self.task_controller.phase_refusal_record(
                                        &mut self.store,
                                        pending.permit(),
                                        &interaction.record().id,
                                        self.clock.now_ms(),
                                        &reason,
                                    )?;
                                    self.store.reject_terminal_request(
                                        &self.session.id,
                                        pending.request_id(),
                                        &reason,
                                    )?;
                                    admission.events.push(self.event(
                                        forge_protocol::contract::SessionEventName::ProviderEvent,
                                        {
                                            #[derive(Serialize)]
                                            struct CompletionRefused<'a> {
                                                kind: &'static str,
                                                code: &'static str,
                                                text: &'a str,
                                            }
                                            CompletionRefused {
                                                kind: "error",
                                                code: "plan_completion_refused",
                                                text: &reason,
                                            }
                                        },
                                    )?);
                                    None
                                }
                            }
                        } else {
                            self.store.reject_terminal_request(
                                &self.session.id,
                                pending.request_id(),
                                "exchange did not complete normally",
                            )?;
                            None
                        }
                    } else {
                        None
                    };
                    if let Some(checkpoint) = finalization.closing_checkpoint.take() {
                        let committed = self.commit_owned_final_checkpoint(
                            interaction,
                            checkpoint,
                            outcome,
                            &mut admission.events,
                            phase.as_ref().map(|(phase, _)| phase),
                        )?;
                        if let Some(reason) = committed.unavailable_reason() {
                            interaction.set_finalization_error(reason);
                        }
                    }
                    if !interaction.record().is_finished() {
                        self.close_foreground_without_checkpoint(
                            interaction,
                            outcome,
                            &mut admission.events,
                            phase.as_ref().map(|(phase, _)| phase),
                        )?;
                    }
                    if let Some((phase, _)) = phase
                        && outcome == crate::session::ExchangeOutcome::Complete
                        && self.task_controller.current()?.is_none()
                        && let Some(now_ms) = interaction.record().completed_at_ms()
                    {
                        let row = phase.completion_row(interaction.record(), now_ms);
                        if let Some(report) = phase.report
                            && !interaction.record().has_content_node(report.id())
                        {
                            interaction.append_content_node(report);
                        }
                        if let Some((_, event)) =
                            crate::session::updates::execution_event(&phase.execution.id, row)
                        {
                            interaction.append_projected_plan_event(Arc::new(event));
                        }
                    }
                    admission.events.push(self.event(
                        forge_protocol::contract::SessionEventName::ExchangeComplete,
                        ExchangeStatus {
                            id: &interaction.record().id,
                            state: interaction.record().state(),
                        },
                    )?);
                    if let Some(warning) = unknown_outcome_warning(interaction.record())? {
                        admission.events.push(warning);
                    }
                    if let Some(PreparedResponse::Success(CommandReply::Prompt(receipt))) =
                        finalization.prepared_response.as_mut()
                    {
                        receipt.exchange.state = interaction.record().state();
                        receipt.session = self.resident_session_view()?;
                    }
                }
                crate::error::ensure!(
                    finalization.prepared_response.is_some(),
                    "settled response is missing"
                );
                crate::error::ensure!(
                    self.exchange_runtime.is_none(),
                    "another foreground runtime is already installed"
                );
                transaction.native.tool_admission.finish_foreground()?;
                self.clear_host_settlement(&transaction.settlement)?;
                self.discard_answered_timeout_feedback(transaction.state.interaction.record())?;
                let response = finalization
                    .prepared_response
                    .take()
                    .context("settled response is missing")?;
                let park = transaction.state.interaction.record().awaiting_input()
                    || finalization.waiting_for_deliverables
                    || (finalization.collection == Some(ForegroundCollection::Restart)
                        && transaction.state.interaction.record().is_waiting());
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
                transaction._check_lease.bind_lifecycle(None)?;
                transaction.delivery_sink = None;
                admission.sink = None;
                if park {
                    if let Some(mut runtime) = transaction.state.runtime.take() {
                        runtime.waiting =
                            Some(Box::new(transaction.state.interaction.into_record()));
                        self.exchange_runtime = Some(runtime);
                    }
                } else if closed_indexed_root {
                    transaction.state.runtime.take();
                    self.publish_indexed_settlement(
                        transaction.state.interaction.into_record(),
                        &mut events,
                    )?;
                }
                drop(admission);
                *dispatch = TurnTransaction::Done(ForegroundResult {
                    response,
                    event: events,
                });
                Ok(ForegroundAction::Finish)
            }
            ForegroundSignal::SettlementReady { checkout, ready } => {
                finalization.settlement_refreshed(checkout, *ready)?;
                self.collect_foreground_observations(transaction)?;
                Ok(ForegroundAction::Wait)
            }
            _ => crate::error::bail!("unexpected finalization signal"),
        }
    }

    /// Stage completion effects under the retained host settlement authority.
    fn prepare_foreground_host_effects(
        &mut self,
        transaction: &mut ForegroundTransaction,
        admission: &mut ForegroundAdmission,
    ) -> Result<ForegroundAction> {
        let finalization = transaction
            .finalization
            .as_mut()
            .context("finalization envelope is missing")?;
        // Revalidate the retained exchange before applying completion effects.
        if finalization.needs_host_revalidation {
            let latest = self
                .owner_current_exchange()?
                .context("settlement exchange disappeared")?;
            crate::error::ensure!(
                latest.id == transaction.state.interaction.record().id,
                "settlement exchange was superseded"
            );
            crate::error::ensure!(
                transaction.state.interaction.record().state() != ExchangeState::Complete,
                "settlement cannot reopen a completed exchange"
            );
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
                return Err(crate::HarnessError::from(error.clone())
                    .context("native completion failed before host application"));
            }
        };
        if output.goal_control.is_some()
            && (finalization.outcome.is_err()
                || !crate::session::tasks::latest_turn_completed_normally(
                    transaction.state.interaction.record(),
                )
                || self.requires_explicit_continuation(transaction.state.interaction.record())?)
        {
            output.goal_control.take();
            finalization.goal_request_rejected = true;
        }
        output.dispatched_task_permit = transaction.dispatched_task_permit.clone();
        output.dispatched_execution_id = transaction.dispatched_execution_id.clone();
        output.dispatched_entry_id = transaction.dispatched_entry_id.clone();
        let mut staged =
            transaction
                .state
                .interaction
                .stage_host_completion(self, output, finalization.mode)?;
        if staged.output.goal_control.is_some()
            && staged.output.plan_question.is_none()
            && self.question_discussion
            && !self.questions.snapshot()?.required_pending()
            && let Some(discussion) = admission.question_discussion.take()
        {
            self.finish_question_discussion(discussion)?;
        }
        if !staged.output.plan_edit.is_empty() || !staged.output.design_patch.is_empty() {
            let plan = self.resident_foreground_plan()?;
            let permit = staged
                .output
                .dispatched_task_permit
                .clone()
                .context("planning effects have no task authority")?;
            let mut queue =
                execution::plan_effect::PlanMutationQueue::new(&mut staged, plan, permit)?;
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
            && transaction
                .state
                .interaction
                .record()
                .elicitation()
                .is_none()
            && !transaction.state.interaction.record().awaiting_input()
            && self.task_controller.current()?.is_none();
        if ordinary_chat {
            self.save_session_completion_metadata()?;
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
                crate::error::ensure!(
                    self.current_plan_id()?.as_deref() == Some(requested.as_str()),
                    "requested plan is not active"
                );
            }
            self.save_session_completion_metadata()?;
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
        self.schedule_remaining_host_effects(finalization, transaction.state.interaction.record())
    }

    /// Stage automatic checks after completion effects have been published.
    fn prepare_foreground_final_checks(
        &mut self,
        transaction: &mut ForegroundTransaction,
        admission: &mut ForegroundAdmission,
    ) -> Result<ForegroundAction> {
        let finalization = transaction
            .finalization
            .as_mut()
            .context("finalization envelope is missing")?;
        // Finish admission bookkeeping before constructing automatic check ownership.
        crate::error::ensure!(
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
            if let crate::session::input::InputPurpose::QuestionContinuation { exchange_id } =
                &admission.purpose
            {
                self.questions.chat_continuation_completed(exchange_id)?;
            }
            finalization.admission_postprocessed = true;
        }
        let interaction = transaction.state.interaction.record();
        let value = CommandReply::Prompt(Box::new(PromptReceipt {
            exchange: SettledExchange {
                id: interaction.id.clone(),
                state: interaction.state(),
            },
            session: self.resident_session_view()?,
            capability: self.capability.clone(),
            checks: None,
        }));
        let mut events = std::mem::take(&mut finalization.events);
        if !finalization.exchange_event_published && !finalization.exchange_event_staged {
            events.push(self.event(
                if interaction.awaiting_input() || !interaction.is_finished() {
                    forge_protocol::contract::SessionEventName::ExchangeUpdated
                } else {
                    forge_protocol::contract::SessionEventName::ExchangeComplete
                },
                ExchangeStatus {
                    id: &interaction.id,
                    state: interaction.state(),
                },
            )?);
            finalization.exchange_event_staged = true;
        }
        if finalization.waiting_for_deliverables {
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
            let action = self.apply_automatic_check_repair(checks, interaction, (value, events))?;
            finalization.repair_active = false;
            return self.apply_final_check_action(finalization, admission.request.id, action);
        }
        // Collection can race a successful native terminal. Its owner still
        // forbids new work; waiting for newly admitted checks would deadlock
        // the command that must release that admission gate.
        let (checks, action) = if admission.automatic_check_owner.is_some()
            || finalization.collection.is_some()
            || transaction.pending_execution_phase.is_some()
            || self.provider_runtime.provider.session_lost()
            || self.requires_explicit_continuation(interaction)?
            || matches!(
                finalization.outcome,
                Err(ProviderError::Cancelled | ProviderError::Interrupted)
            ) {
            (
                None,
                check_admission::AutomaticCheckAction::Finish((value, events)),
            )
        } else {
            self.begin_foreground_automatic_checks((value, events), finalization.mode, interaction)?
        };
        {
            finalization.checks = checks;
        }
        self.apply_final_check_action(finalization, admission.request.id, action)
    }

    /// Advance checkpoint or settlement ownership after publication drains.
    fn complete_foreground_publication(
        &mut self,
        transaction: &mut ForegroundTransaction,
        admission: &mut ForegroundAdmission,
    ) -> Result<ForegroundAction> {
        let finalization = transaction
            .finalization
            .as_mut()
            .context("finalization envelope is missing")?;
        // Commit the final publication barrier or admit an owned continuation.
        if finalization.phase == FinalizationPhase::FinalDrain {
            if self.checkpoint.is_some()
                && finalization.closing_checkpoint.is_none()
                && transaction.state.interaction.record().state() == ExchangeState::Finalizing
                && transaction
                    .state
                    .interaction
                    .record()
                    .finalization_error
                    .is_none()
            {
                let exchange = transaction.state.interaction.record();
                let outcome = exchange
                    .finalization_outcome()
                    .context("missing admitted close outcome")?;
                let job = self.prepare_final_checkpoint(exchange, outcome)?;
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
                    use crate::session::provider::submission::SubmissionRetirement;
                    requirement = match receipt.retire_prepared()? {
                        SubmissionRetirement::Cancelled => {
                            SettlementRequirement::CollectedUndispatched
                        }
                        SubmissionRetirement::Sending | SubmissionRetirement::Accepted => {
                            SettlementRequirement::Native
                        }
                    };
                }
                if matches!(
                    finalization.outcome,
                    Err(ProviderError::Interrupted | ProviderError::Cancelled)
                ) && self.provider_runtime.provider.session_lost()
                {
                    requirement =
                        SettlementRequirement::LostBinding(self.provider_runtime.provider.clone());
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
        let exchange = transaction.state.interaction.record();
        let native_stopped = self.requires_explicit_continuation(exchange)?;
        let unknown_outcome = exchange.turn.last().is_some_and(|turn| {
            matches!(
                turn.state(),
                forge_exchange::turn::TurnState::Finished {
                    outcome: forge_exchange::turn::TurnOutcome::Unknown,
                }
            )
        });
        if !native_stopped
            && !unknown_outcome
            && let Some((request, events)) = transaction
                .state
                .interaction
                .prepare_owned_clarification(self, &transaction.request, admission)?
        {
            let mut delivery = self.prepare_provider_delivery(AppliedProviderEvent::None)?;
            delivery.events = events;
            finalization.clarification_request = Some(request);
            finalization.phase = FinalizationPhase::ClarificationPublication;
            return Ok(ForegroundAction::Effect(
                ForegroundJob::ClarificationPublication(delivery),
            ));
        }
        // A cancel can arrive after the last turn completes but before the exchange settles.
        let cancelled = matches!(
            finalization.collection,
            Some(ForegroundCollection::Cancel(_))
        );
        let outcome = match &finalization.outcome {
            Ok(_) if cancelled => crate::session::ExchangeOutcome::Cancelled,
            Ok(_) if unknown_outcome => crate::session::ExchangeOutcome::Unknown,
            Ok(_) if native_stopped => crate::session::ExchangeOutcome::Interrupted,
            Ok(_) => crate::session::ExchangeOutcome::Complete,
            Err(ProviderError::Cancelled) => crate::session::ExchangeOutcome::Cancelled,
            Err(ProviderError::Interrupted) => crate::session::ExchangeOutcome::Interrupted,
            Err(_) => crate::session::ExchangeOutcome::Failed,
        };
        if outcome == crate::session::ExchangeOutcome::Complete
            && let Some(planning) = admission.planning.as_ref()
        {
            let interaction = transaction.state.interaction.record();
            let turn = crate::session::tasks::TaskTurnId {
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
        use forge_provider_api::forge::TurnKind;
        let delivered_question_replies = match transaction.request.input.turn().kind() {
            TurnKind::QuestionResponse { response } => std::slice::from_ref(response),
            TurnKind::QuestionBatch { responses } => responses.as_slice(),
            _ => &[],
        };
        transaction.state.interaction.effects_delivered(
            self,
            finalization,
            runtime,
            outcome,
            delivered_question_replies,
        )
    }

    /// Advance automatic checks without retaining the session state during discovery or execution.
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
            AutomaticCheckAction::Run(job) => Ok(ForegroundAction::Effect(
                ForegroundJob::AutomaticCheckRun(job),
            )),
            AutomaticCheckAction::Publish { update, result } => {
                finalization.check_result = Some(result);
                finalization.phase = FinalizationPhase::CheckDiagnostic;
                let delivery =
                    self.prepare_provider_delivery(AppliedProviderEvent::Update(*update))?;
                Ok(ForegroundAction::Effect(
                    ForegroundJob::FinalResponsePublication(delivery, None),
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
        mut result: (CommandReply, Vec<SessionEvent>),
    ) -> Result<ForegroundAction> {
        if finalization.mode != PromptMode::Background
            && finalization.collection.is_none()
            && !self.provider_runtime.provider.session_lost()
            && finalization.closing_outcome != Some(crate::session::ExchangeOutcome::Unknown)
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
                    forge_protocol::contract::SessionEventName::BackgroundError,
                    FailureTrace {
                        error: format!(
                            "Automatic compaction failed: {}",
                            crate::session::state::display_error_chain(&error)
                        ),
                    },
                )?),
            }
        }
        self.prepare_final_response(finalization, request_id, result)
    }

    fn prepare_final_response(
        &mut self,
        finalization: &mut ForegroundFinalization,
        request_id: u64,
        (value, mut events): (CommandReply, Vec<SessionEvent>),
    ) -> Result<ForegroundAction> {
        self.refresh_input_schedule()?;
        let response = if matches!(finalization.outcome, Err(ProviderError::Interrupted)) {
            let (code, message) = if self.provider_runtime.provider.session_lost() {
                ("provider_session_lost", "Provider session binding was lost")
            } else {
                ("turn_interrupted", "Provider turn interrupted")
            };
            PreparedResponse::Failure(Response::failure(request_id, code, message))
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
            PreparedResponse::Failure(Response::failure(request_id, code, message))
        } else {
            PreparedResponse::Success(value)
        };
        let exchange = self.owner_current_exchange()?;
        let linked_diff = match (&exchange, &self.workspace_kind, self.session.purpose) {
            (
                Some(exchange),
                crate::workspace::WorkspaceKind::Git(workspace),
                crate::session::SessionPurpose::Conversation,
            ) if finalization.outcome.is_ok() => {
                crate::session::presentation::linked_diff::Capture::prepare(
                    workspace,
                    &self.repositories,
                    exchange,
                )
                .map(Box::new)
            }
            _ => None,
        };
        let patch = match exchange {
            Some(exchange) => self.publish_retained_root_status(&exchange)?,
            None => self.publish_idle_status()?,
        };
        let mut delivery =
            self.prepare_provider_delivery(AppliedProviderEvent::Timeline(patch.into_change()))?;
        events.append(&mut delivery.events);
        delivery.events = events;
        finalization.prepared_response = Some(response);
        finalization.phase = FinalizationPhase::FinalPublication;
        Ok(ForegroundAction::Effect(
            ForegroundJob::FinalResponsePublication(delivery, linked_diff),
        ))
    }

    /// Retain progress from the recorded planning response for exchange close.
    fn retain_owned_planning_progress(
        &mut self,
        context: &execution::admission::PlanningContext,
        interaction: &Exchange,
    ) -> Result<()> {
        let Some(current) = self.task_controller.current()?.filter(|task| matches!(&task.workflow,
            crate::session::tasks::WorkflowSnapshot::Plan { plan } if plan.artifact.id == context.plan_id && !plan.paused)) else { return Ok(()) };
        if context.permit.validate_observation(Some(&current)).is_err() {
            return Ok(());
        }
        let crate::session::tasks::WorkflowSnapshot::Plan { plan } = &current.workflow else {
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
        if !crate::session::tasks::latest_turn_completed_normally(interaction) {
            return Ok(());
        }
        let progressed = if context.configures_checks {
            // A setup turn that saved a validated configuration starts the retained planning
            // request; otherwise the observation below continues setup within its budget.
            // Progress is exactly that advance, which requires a recorded configuration save.
            // A digest comparison would disagree with it: re-approving identical checks
            // advances without changing the digest, and an unrecorded edit changes the
            // digest without saving setup.
            self.advance_configured_plan_now(Some(crate::session::tasks::TaskTurnId {
                exchange_ordinal: interaction.ordinal,
                turn_ordinal: interaction.turn.len(),
            }))? || !self.plan_is_configuring_checks()?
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
            Err(error) if matches!(error.kind(), crate::error::HarnessError::StaleTask(_)) => {
                Ok(())
            }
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
            .map(
                |batch| crate::session::provider::session_execution::HostEffectId {
                    batch_revision: batch.revision,
                    kind: crate::session::provider::session_execution::HostEffectKind::PlanSubmit,
                    ordinal: 0,
                },
            )
            .context("plan submission has no batch provenance")?;
        let permit = staged
            .output
            .dispatched_task_permit
            .clone()
            .context("plan submission task authority is missing")?;
        permit.validate(self.task_controller.current()?.as_ref())?;
        let plan = match &finalization.plan_current {
            Some(plan) => plan.clone(),
            None => self.resident_foreground_plan()?,
        };
        let job = execution::plan_effect::PlanSubmissionJob {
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
            .map(
                |batch| crate::session::provider::session_execution::HostEffectId {
                    batch_revision: batch.revision,
                    kind: crate::session::provider::session_execution::HostEffectKind::PlanQuestion,
                    ordinal: 0,
                },
            )
            .context("plan question has no batch provenance")?;
        let permit = staged
            .output
            .dispatched_task_permit
            .as_ref()
            .context("plan question task authority is missing")?;
        permit.validate(self.task_controller.current()?.as_ref())?;
        let plan = match &finalization.plan_current {
            Some(plan) => plan.clone(),
            None => self.resident_foreground_plan()?,
        };
        let job = execution::plan_effect::PlanQuestionJob {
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

    /// Read the canonical planning artifact authorized by the current task owner.
    pub(super) fn resident_foreground_plan(&self) -> Result<PlanRecord> {
        self.observer
            .admission
            .runtime()?
            .active_plan
            .as_deref()
            .cloned()
            .context("planning turn has no active canonical plan")
    }

    fn apply_nonplan_question(
        &mut self,
        finalization: &mut ForegroundFinalization,
        interaction: &mut crate::session::state::ActiveExchange,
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
        let Some(effect) = interaction.apply_owned_question_effect(self, staged)? else {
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
            interaction.record(),
        )?))
    }

    fn finish_nonplan_question_effects(
        &mut self,
        finalization: &mut ForegroundFinalization,
        interaction: &Exchange,
    ) -> Result<ForegroundAction> {
        self.schedule_remaining_host_effects(finalization, interaction)
    }

    /// Capture goal evidence outside the session state and retain its per-turn receipt.
    fn schedule_remaining_host_effects(
        &mut self,
        finalization: &mut ForegroundFinalization,
        interaction: &Exchange,
    ) -> Result<ForegroundAction> {
        use crate::session::provider::session_execution::ResultEffectAdmission;
        if finalization.goal_request_rejected {
            return self.finish_goal_effects(finalization);
        }
        let staged = finalization
            .staged
            .as_mut()
            .context("host completion is missing")?;
        if let Some(read_plan_id) = staged.output.plan_read.take() {
            crate::error::ensure!(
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
            && task.status() == crate::session::tasks::TaskStatus::Running
            && task.entry_accepted()
            && snapshot.questions.iter().any(|question| {
                question.exchange_id == interaction.id
                    && question.task_id.as_deref() == Some(task.id.as_str())
                    && question.requirement
                        == crate::session::questions::QuestionRequirement::Required
                    && question.delivery == crate::session::questions::QuestionDelivery::Message
            })
        {
            self.task_controller.question_gate_record(
                &mut self.store,
                &task.permit(),
                &interaction.id,
                self.clock.now_ms(),
            )?;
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
        let task = self.task_controller.current()?.filter(|task| {
            task.kind() != crate::session::tasks::TaskKind::Plan
                && permit.validate_observation(Some(task)).is_ok()
        });
        if task.is_none() && staged.output.goal_control.is_none() {
            return self.finish_goal_effects(finalization);
        }
        let id = interaction::goal_evidence_id(staged)?;
        // Repair the in-memory ledger only when a commit may have lost its acknowledgement.
        if let Some(control) = &staged.output.goal_control
            && finalization.settlement.effect_is_ambiguous(id)?
        {
            match self
                .store
                .terminal_disposition(&self.session.id, &control.request_id)?
            {
                Some(crate::history::TerminalDisposition::Committed {
                    result: crate::history::TerminalResult::Goal(result),
                }) => {
                    let (_, _, goal) = *result;
                    finalization.settlement.reconcile_terminal_effect(
                        id,
                        Some(
                            crate::session::provider::session_execution::HostEffectOutput {
                                nodes: Vec::new(),
                                events: vec![self.event(
                                    forge_protocol::contract::SessionEventName::GoalChanged,
                                    goal,
                                )?],
                                elicitation: None,
                                awaiting_input: false,
                                publication_drained: false,
                                plan_document: None,
                                plan_record: None,
                            },
                        ),
                    )?;
                }
                Some(crate::history::TerminalDisposition::Pending) => {
                    finalization
                        .settlement
                        .reconcile_terminal_effect(id, None)?;
                }
                _ => {}
            }
        }
        let effect = if task.is_some() {
            finalization.settlement.begin_result_effect(id)?
        } else if let Some(output) = finalization.settlement.applied_result(id)? {
            ResultEffectAdmission::Applied(output)
        } else {
            return self.finish_goal_effects(finalization);
        };
        if !staged.expected_effects.contains(&id) {
            staged.expected_effects.push(id);
        }
        match effect {
            ResultEffectAdmission::Applied(output) => {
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
            ResultEffectAdmission::Apply(guard) => {
                match &task.context("goal task disappeared")?.workflow {
                    crate::session::tasks::WorkflowSnapshot::Goal { .. }
                        if self.checkpoint.is_some()
                            && staged.output.goal_control.is_none()
                            && !staged.output.evidence.structured_complete
                            && !staged.output.evidence.structured_blocked =>
                    {
                        self.commit_owned_execution_evidence(
                            finalization,
                            interaction,
                            permit,
                            guard,
                            None,
                        )
                    }
                    crate::session::tasks::WorkflowSnapshot::Goal { goal } => {
                        let previous_id = goal.observed_checkpoint.clone();
                        let previous = previous_id
                            .as_ref()
                            .map(|id| {
                                self.resident_task_checkpoint
                                    .as_ref()
                                    .filter(|checkpoint| checkpoint.id == *id)
                                    .cloned()
                                    .context("goal workspace checkpoint is not resident")
                            })
                            .transpose()?;
                        let job = execution::goal_effect::GoalProgressJob {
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
                    crate::session::tasks::WorkflowSnapshot::Implement { .. } => {
                        if let Some(progress) = self.prepare_plan_progress(interaction)? {
                            let job = execution::goal_effect::ExecutionProgressJob {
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
                    crate::session::tasks::WorkflowSnapshot::Plan { .. } => {
                        guard.cancel_definite()?;
                        self.finish_goal_effects(finalization)
                    }
                }
            }
        }
    }

    /// Commit Execute-plan progress and its goal evidence under the retained effect receipt.
    fn commit_owned_execution_evidence(
        &mut self,
        finalization: &mut ForegroundFinalization,
        interaction: &Exchange,
        permit: crate::session::tasks::TaskPermit,
        mut guard: crate::session::provider::session_execution::HostEffectGuard,
        progress: Option<execution_progress::PlanProgressResult>,
    ) -> Result<ForegroundAction> {
        use crate::session::provider::session_execution::HostEffectOutput;
        // A task the user replaced while this turn ran no longer owns its evidence, and the turn
        // settles normally without it.
        if permit
            .validate_observation(self.task_controller.current()?.as_ref())
            .is_err()
        {
            guard.cancel_definite()?;
            return self.finish_goal_effects(finalization);
        }
        let has_progress = progress.is_some();
        guard.begin_mutation();
        let changed = match progress {
            Some(progress) => match self.commit_plan_progress(progress) {
                Ok(changed) => changed,
                Err(error) => {
                    if matches!(error.kind(), crate::error::HarnessError::StaleTask(_))
                        || matches!(
                            error.kind(),
                            crate::error::HarnessError::WorkingDocumentChanged(_)
                        )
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
        let turn = crate::session::tasks::TaskTurnId {
            exchange_ordinal: interaction.ordinal,
            turn_ordinal: interaction.turn.len(),
        };
        let mut events = Vec::new();
        if let Err(error) = self.apply_goal_evidence_strict(
            evidence,
            evidence_permit,
            (
                turn,
                crate::session::updates::TimelineOwner::exchange(interaction),
            ),
            staged.output.goal_control.as_ref(),
            None,
            &mut events,
        ) {
            if !has_progress && matches!(error.kind(), crate::error::HarnessError::StaleTask(_)) {
                guard.cancel_definite()?;
                return self.finish_goal_effects(finalization);
            }
            return Err(error);
        }
        let id = interaction::goal_evidence_id(staged)?;
        guard.commit_output(HostEffectOutput {
            nodes: Vec::new(),
            events: events.clone(),
            elicitation: None,
            awaiting_input: false,
            publication_drained: false,
            plan_document: None,
            plan_record: None,
        })?;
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
        dispatch: &mut TurnTransaction,
    ) -> Result<ForegroundAction> {
        let TurnTransaction::Finalizing {
            transaction,
            admission,
        } = dispatch
        else {
            crate::error::bail!("goal evidence has no finalizing owner");
        };
        let finalization = transaction
            .finalization
            .as_mut()
            .context("finalization envelope is missing")?;
        crate::error::ensure!(
            finalization.goal_waiting_questions,
            "goal evidence is not waiting for questions"
        );
        if let Some(discussion) = admission.question_discussion.take() {
            self.finish_question_discussion(discussion)?;
        }
        if let Some(owner) =
            self.retained_settlement_exchange(&transaction.state.interaction.record().id)?
        {
            transaction.state.interaction.restore_question_state(&owner);
        }
        let snapshot = self.questions.snapshot()?;
        if snapshot.required_pending()
            || snapshot.required_in_exchange(&transaction.state.interaction.record().id)
            || transaction.state.interaction.record().awaiting_input()
            || self.question_discussion
        {
            transaction.question_enabled = true;
            return Ok(ForegroundAction::Wait);
        }
        finalization.goal_waiting_questions = false;
        self.schedule_remaining_host_effects(finalization, transaction.state.interaction.record())
    }

    /// Apply captured workspace and goal evidence only to the still-current task owner.
    fn commit_owned_goal_progress(
        &mut self,
        finalization: &mut ForegroundFinalization,
        interaction: &Exchange,
        result: execution::goal_effect::GoalProgressResult,
    ) -> Result<ForegroundAction> {
        use crate::session::provider::session_execution::HostEffectOutput;
        let execution::goal_effect::GoalProgressResult {
            workspace,
            changed,
            previous_id,
            permit,
            mut guard,
        } = result;
        // The task changed while the workspace was captured; the turn settles without evidence.
        if permit
            .validate_observation(self.task_controller.current()?.as_ref())
            .is_err()
        {
            guard.cancel_definite()?;
            return self.finish_goal_effects(finalization);
        }
        guard.begin_mutation();
        let staged = finalization
            .staged
            .as_mut()
            .context("host completion is missing")?;
        staged.output.evidence.workspace_changed = changed;
        let (evidence, evidence_permit) = staged.output.goal_evidence();
        let turn = crate::session::tasks::TaskTurnId {
            exchange_ordinal: interaction.ordinal,
            turn_ordinal: interaction.turn.len(),
        };
        let mut events = Vec::new();
        if let Err(error) = self.apply_goal_evidence_strict(
            evidence,
            evidence_permit,
            (
                turn,
                crate::session::updates::TimelineOwner::exchange(interaction),
            ),
            staged.output.goal_control.as_ref(),
            Some((&workspace, previous_id)),
            &mut events,
        ) {
            if matches!(error.kind(), crate::error::HarnessError::StaleTask(_)) {
                guard.cancel_definite()?;
                return self.finish_goal_effects(finalization);
            }
            if matches!(
                error.kind(),
                crate::error::HarnessError::TaskProgressRolledBack(_)
            ) {
                guard.cancel_definite()?;
            }
            return Err(error);
        }
        let id = interaction::goal_evidence_id(staged)?;
        guard.commit_output(HostEffectOutput {
            nodes: Vec::new(),
            events: events.clone(),
            elicitation: None,
            awaiting_input: false,
            publication_drained: false,
            plan_document: None,
            plan_record: None,
        })?;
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
        self.save_session_completion_metadata()?;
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
            crate::error::ensure!(read_plan_id == plan.id, "requested plan is not active");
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
        crate::error::ensure!(
            task.kind() == crate::session::tasks::TaskKind::Plan,
            "plan submission task changed"
        );
        self.save_session_completion_metadata()?;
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
        use crate::history::test::event_history;
        use crate::session::checks::{CheckState, ConfigSnapshot};
        use crate::session::provider::{events::QueueItem, mock_response::MockResponseCommand};
        use forge_provider_api::testing::{
            TestInputAcceptance, TestPromptScript, TestPromptTerminal,
        };

        let workspace = crate::session::state::test::repository();
        let data = tempfile::tempdir()?;
        crate::session::checks::configure_fixture(workspace.path());
        let mut session_state = SessionState::initialize(
            forge_provider_fixtures::catalog(),
            crate::session::state::test::initialize_request(
                workspace.path(),
                data.path(),
                "indexed-check-owner",
            ),
        )?;
        let id = session_state.session.id.clone();
        session_state.checkpoint = None;
        session_state
            .provider_runtime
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
        let TurnTransaction::Admitting(mut admission) = session_state.begin_foreground_dispatch(
            Request::new(
                1,
                "session.active.prompt.submit",
                PromptParameters { text: "finish" },
            )?,
            publication,
        )?
        else {
            crate::error::bail!("fixture did not admit a prompt");
        };
        let mut staged = session_state.stage_foreground_interaction(
            "finish",
            PromptMode::Chat,
            Some(&ExchangeAdmission::chat("finish".into())),
            ProviderInput::from_user_text("finish"),
        )?;
        session_state.begin_exchange_runtime(&mut staged.exchange, session_state.clock.now_ms())?;
        let engine = session_state
            .execution_registry()
            .owner(crate::session::provider::ThreadOwner::root(&id))
            .await?;
        let mut transaction =
            session_state.construct_foreground_transaction(&mut Some(staged), engine)?;

        let exchange_id = transaction.state.interaction.record().id.clone();
        let mut check =
            forge_exchange::test_support::check_run("explicit-run", &id, &exchange_id, 2);
        check.workspace = workspace.path().to_string_lossy().into_owned();
        check.state = CheckState::Running;
        check.context = Some(forge_exchange::checks::model::CheckRunContext {
            automatic: false,
            trigger: "Explicit project checks".into(),
            task_id: None,
            snapshot: ConfigSnapshot::load(workspace.path())?,
            overrides: Default::default(),
            task_overrides: Default::default(),
            changed_files: Vec::new(),
        });
        assert!(
            session_state
                .store
                .event_check_write(&check, None)?
                .is_some()
        );

        let attempt = transaction
            .native
            .pending_submission
            .take()
            .context("no native submission")?
            .await?;
        let ProviderAttempt::Ready(outcome) = attempt else {
            crate::error::bail!("mock attempt was stale");
        };
        let outcome = (*outcome)?;
        session_state.collect_foreground_observations(&mut transaction)?;
        while let Some(observation) = transaction.pending_session_observations.pop_front() {
            if matches!(&observation, QueueItem::Event(crate::session::provider::HarnessEvent::Native { event, .. })
                if matches!(event.as_ref(), forge_provider_api::ProviderEvent::Turn { .. }))
            {
                session_state
                    .apply_foreground_observation(&mut transaction, observation)?
                    .deliver()
                    .await?;
            }
        }
        assert!(
            transaction
                .state
                .interaction
                .record()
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
        transaction.state.interaction.effects_delivered(
            &mut session_state,
            &mut finalization,
            transaction.state.runtime.as_mut().context("no runtime")?,
            crate::session::ExchangeOutcome::Complete,
            &[],
        )?;
        assert!(finalization.take_check_request());
        assert_eq!(
            transaction.state.interaction.record().state(),
            ExchangeState::Finalizing
        );
        let reopened = event_history(data.path())?;
        assert_eq!(
            reopened
                .load_exchange(&exchange_id)?
                .context("missing exchange")?
                .state(),
            ExchangeState::Running
        );
        check.state = CheckState::Interrupted;
        check.completed_at_ms = Some(3);
        session_state.store.event_check_write(&check, None)?;
        assert_eq!(
            reopened
                .load_exchange(&exchange_id)?
                .context("missing exchange")?
                .state(),
            ExchangeState::Running
        );

        finalization.set_collection(ForegroundCollection::Cancel(
            crate::session::command::CancelledInputPolicy::Retain,
        ));
        transaction.finalization = Some(finalization);
        let action =
            session_state.prepare_foreground_final_checks(&mut transaction, &mut admission)?;
        let mut dispatch = TurnTransaction::Finalizing {
            transaction: Box::new(transaction),
            admission,
        };
        let ForegroundAction::Effect(ForegroundJob::FinalResponsePublication(publication, _)) =
            action
        else {
            crate::error::bail!("check interruption did not prepare final publication");
        };
        let events = publication.deliver().await?;
        session_state.step_foreground(
            &mut dispatch,
            ForegroundSignal::FinalResponsePublished(Ok(events), None),
        )?;
        let ForegroundAction::Effect(commit @ ForegroundJob::SettlementCommit { .. }) =
            session_state.step_foreground(&mut dispatch, ForegroundSignal::PublicationDrained)?
        else {
            crate::error::bail!("final publication did not request native settlement");
        };
        assert_eq!(
            reopened
                .load_exchange(&exchange_id)?
                .context("missing exchange")?
                .state(),
            ExchangeState::Running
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
            ExchangeState::Running
        );
        assert!(matches!(
            session_state.step_foreground(&mut dispatch, acknowledged)?,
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
        SessionState,
        ForegroundTransaction,
        Box<ForegroundAdmission>,
        tempfile::TempDir,
        tempfile::TempDir,
    )> {
        let workspace = crate::session::state::test::repository();
        let data = tempfile::tempdir()?;
        let mut session_state =
            crate::session::state::test::fixture_state(workspace.path(), data.path());
        session_state.checkpoint = None;
        let (publication, _updates) = publication::channel();
        let TurnTransaction::Admitting(admission) = session_state.begin_foreground_dispatch(
            Request::new(
                1,
                "session.active.prompt.submit",
                PromptParameters { text: "finish" },
            )?,
            publication,
        )?
        else {
            crate::error::bail!("fixture did not admit a prompt")
        };
        let mut staged = session_state.stage_foreground_interaction(
            "finish",
            PromptMode::Chat,
            Some(&ExchangeAdmission::chat("finish".into())),
            ProviderInput::from_user_text("finish"),
        )?;
        session_state.begin_exchange_runtime(&mut staged.exchange, session_state.clock.now_ms())?;
        let engine = session_state
            .execution_registry()
            .owner(crate::session::provider::ThreadOwner::root(
                &session_state.session.id,
            ))
            .await?;
        let transaction =
            session_state.construct_foreground_transaction(&mut Some(staged), engine)?;
        Ok((session_state, transaction, admission, workspace, data))
    }

    /// Keep late publications and stale continuations from restarting a cancelled turn.
    #[tokio::test]
    async fn cancelled_continuations_never_restart_native_work() -> Result<()> {
        for phase in [
            FinalizationPhase::ClarificationPublication,
            FinalizationPhase::CheckRepairPublication,
            FinalizationPhase::ResumeStale,
        ] {
            cancelled_continuation(phase).await?;
        }
        cancelled_compaction_publication_advances_without_starting_work().await
    }

    async fn cancelled_compaction_publication_advances_without_starting_work() -> Result<()> {
        let (mut session_state, mut transaction, mut admission, _workspace, _data) =
            finalizing_fixture().await?;
        let mut finalization = ForegroundFinalization::new(
            admission.take_submission()?,
            PromptMode::Chat,
            Vec::new(),
            Ok(ProviderCompletion::default()),
            transaction.settlement.clone(),
            None,
            Some(ForegroundCollection::Cancel(
                crate::session::command::CancelledInputPolicy::Retain,
            )),
        );
        finalization.phase = FinalizationPhase::AutoCompactionStart;
        finalization.check_result = Some((CommandReply::Empty, Vec::new()));
        session_state.capability.native_compact = true;
        session_state.session.provider_session_id = Some("fixture-history".into());
        let (job, _) = session_state.prepare_owned_compaction(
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
        let action = session_state.step_foreground(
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
        let action = session_state.step_foreground(
            &mut dispatch,
            ForegroundSignal::AutoCompactionPublished(Ok(Vec::new())),
        )?;
        assert!(
            matches!(
                action,
                ForegroundAction::Effect(ForegroundJob::FinalResponsePublication(..))
            ),
            "cancelled compaction did not advance to response publication"
        );
        Ok(())
    }

    /// Drive one publication race directly through its retained finalization state.
    async fn cancelled_continuation(phase: FinalizationPhase) -> Result<()> {
        let (mut session_state, mut transaction, mut admission, _workspace, _data) =
            finalizing_fixture().await?;
        let mut finalization = ForegroundFinalization::new(
            admission.take_submission()?,
            PromptMode::Chat,
            Vec::new(),
            Ok(ProviderCompletion::default()),
            transaction.settlement.clone(),
            None,
            Some(ForegroundCollection::Cancel(
                crate::session::command::CancelledInputPolicy::Retain,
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
            session_state.step_foreground(&mut dispatch, signal)?,
            ForegroundAction::Wait
        ));
        let TurnTransaction::Finalizing { transaction, .. } = dispatch else {
            crate::error::bail!("cancelled continuation restarted native execution");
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
