use super::*;

/// Retain the host request and its settlement authority until acknowledgment.
pub(crate) struct ExchangeFinish {
    pub(crate) submission: Option<PromptRollback>,
    pub(crate) mode: PromptMode,
    pub(crate) events: Vec<SessionEvent>,
    pub(crate) outcome: Result<TurnReport, ProviderError>,
    pub(super) settlement: Arc<crate::session::provider::threads::SettlementCell>,
    question_override: Option<TurnReport>,
    pub(super) staged: Option<Box<turn_report::PendingTurnActions>>,
    pub(super) goal_request_rejected: bool,
    pub(crate) goal_waiting_questions: bool,
    pub(super) closing_checkpoint: Option<checkpoint_settlement::FinalCheckpointResult>,
    pub(super) closing_outcome: Option<crate::session::ExchangeOutcome>,
    pub(super) waiting_for_checks: bool,
    pub(super) reply: Option<Result<CommandReply, ProtocolError>>,

    pub(super) exchange_event_queued: bool,
    pub(super) input_finalized: bool,
    pub(super) planning_progress_turn: Option<crate::task::TaskTurnId>,
    pub(super) revalidate_exchange: bool,
    pub(super) phase: FinalizationPhase,
    pub(super) collection: Option<StopReason>,
}

#[derive(Clone, Copy, Eq, PartialEq, serde::Serialize)]
#[serde(rename_all = "snake_case")]
pub(in crate::session::exchange) enum FinalizationPhase {
    ApplyReport,
    ApplyingReport,
    SendingUpdates,
    WaitingBackgroundTerminal,
    InitialCheckpoint,
    PrepareFinalResponse,
    PreparingFinalResponse,
    SendingAnswers,
    SendingReply,
    FinalDrain,
    SettlementCheckpoint,
    AcknowledgingTurn,
    RefreshSettlement,
    ResumeStale,
    ResumingStale,
    WaitingStaleQuestion,
    Complete,
}

impl ExchangeFinish {
    /// Identify the finalization step currently waiting for a signal.
    pub(in crate::session::exchange) fn phase(&self) -> FinalizationPhase {
        self.phase
    }

    /// Capture a collection transition authorized by the exchange owner before reading native termination.
    pub(crate) fn set_collection(&mut self, disposition: StopReason) {
        self.collection = Some(disposition);
        if self.phase == FinalizationPhase::WaitingStaleQuestion {
            self.phase = FinalizationPhase::ResumeStale;
        }
    }

    pub(in crate::session::exchange) fn wait_for_retry_answer(&mut self) {
        self.phase = FinalizationPhase::WaitingStaleQuestion;
    }

    /// Reuse the original prompt when a clarification or retry ends.
    pub(in crate::session::exchange) fn resume(
        &mut self,
        outcome: Result<TurnReport, ProviderError>,
        question_override: Option<TurnReport>,
    ) -> Result<()> {
        crate::error::ensure!(
            matches!(
                self.phase,
                FinalizationPhase::SendingAnswers | FinalizationPhase::ResumingStale
            ),
            "no pending question or retry"
        );
        self.outcome = outcome;
        self.question_override = question_override;
        self.staged = None;
        self.goal_request_rejected = false;
        self.closing_checkpoint = None;
        self.closing_outcome = None;
        self.phase = FinalizationPhase::ApplyReport;
        Ok(())
    }

    /// Issue one request per phase while the session waits for its result.
    pub(in crate::session::exchange) fn next_signal(&mut self) -> Option<ExchangeEvent> {
        use FinalizationPhase::*;
        let (phase, signal) = match self.phase {
            ApplyReport => (ApplyingReport, ExchangeEvent::ApplyTurnReport),
            PrepareFinalResponse => (
                PreparingFinalResponse,
                ExchangeEvent::FinalizeResponseRequested,
            ),
            ResumeStale => (ResumingStale, ExchangeEvent::ResumeStaleRequested),
            _ => return None,
        };
        self.phase = phase;
        Some(signal)
    }

    /// Wait for pending updates and outstanding jobs.
    pub(super) fn wait_for_updates(&mut self) -> Result<ExchangeAction> {
        crate::error::ensure!(
            self.phase == FinalizationPhase::ApplyingReport,
            "no pending provider changes"
        );
        self.phase = FinalizationPhase::SendingUpdates;
        Ok(ExchangeAction::WaitForUpdates)
    }

    /// Send updates when the last terminal exits or collection takes over.
    pub(in crate::session::exchange) fn take_background_close(&mut self, exchange: &Exchange) -> bool {
        if self.phase != FinalizationPhase::WaitingBackgroundTerminal
            || (self.collection.is_none() && exchange.has_running_background_terminals())
        {
            return false;
        }
        self.phase = FinalizationPhase::SendingUpdates;
        true
    }
    /// Create a heap-owned envelope retained across host settlement phases.
    pub(crate) fn new(
        submission: PromptRollback,
        mode: PromptMode,
        events: Vec<SessionEvent>,
        outcome: Result<TurnReport, ProviderError>,
        settlement: Arc<crate::session::provider::threads::SettlementCell>,
        question_override: Option<TurnReport>,
        collection: Option<StopReason>,
    ) -> Box<Self> {
        Box::new(Self {
            submission: Some(submission),
            mode,
            events,
            outcome,
            settlement,
            question_override,
            staged: None,
            goal_request_rejected: false,
            goal_waiting_questions: false,
            closing_checkpoint: None,
            closing_outcome: None,
            waiting_for_checks: false,
            reply: None,

            exchange_event_queued: false,
            input_finalized: false,
            planning_progress_turn: None,
            revalidate_exchange: false,
            phase: FinalizationPhase::ApplyReport,
            collection,
        })
    }

    /// Advance only after the session has applied the changes and sent the updates.
    pub(super) fn after_updates(
        &mut self,
        live: &mut Session,
        checkpoint: &mut Option<checkpoints::CheckpointTask>,
        active: &mut ActiveExchange,
        outcome: crate::session::ExchangeOutcome,
        question_replies_sent: &[forge_provider_api::QuestionReply],
    ) -> Result<ExchangeAction> {
        crate::error::ensure!(
            self.phase == FinalizationPhase::SendingUpdates,
            "no pending editor updates"
        );
        self.settlement.validate_mutations()?;
        self.events
            .extend(live.retire_agents(&active.record().id)?);
        if outcome == crate::session::ExchangeOutcome::Interrupted
            && live.provider_runtime.provider.session_lost()
        {
            live.cancel_exchange_questions(&active.record().id)?;
            active.record_mut().finish_open_turns(outcome, live.clock.now_ms())?;
            let (_, events) = live.cancel_pending_work(None)?;
            self.events.extend(events);
        }
        if outcome == crate::session::ExchangeOutcome::Cancelled
            && self.collection == Some(StopReason::Pause)
        {
            if checkpoint.is_some() {
                self.phase = FinalizationPhase::InitialCheckpoint;
                return Ok(ExchangeAction::Wait);
            }
            return self.settle_collected_restart(live, active);
        }
        let exchange = active.record();
        if outcome == crate::session::ExchangeOutcome::Cancelled {
            live.cancel_exchange_questions(&exchange.id)?;
        } else if outcome == crate::session::ExchangeOutcome::Complete
            && live
                .view.questions
                .has_required_exchange_work(&exchange.id, question_replies_sent)?
        {
            // A detached answer can arrive before the native turn releases its required question.
            active.record_mut().set_awaiting_input(true);
            let patch = live.pause_for_next_turn(active)?;
            return self.finish_waiting_turn(patch);
        }
        if exchange.awaiting_input() && outcome != crate::session::ExchangeOutcome::Cancelled {
            let patch = live.update_shared_exchange(active.shared_mut())?;
            return self.finish_waiting_turn(patch);
        }
        if exchange.state() == ExchangeState::Running
            && outcome == crate::session::ExchangeOutcome::Complete
            && self.collection.is_none()
            && live.view.check_runner.has_pending_checks(&exchange.id)?
        {
            let patch = live.pause_for_next_turn(active)?;
            self.waiting_for_checks = true;
            return self.finish_waiting_turn(patch);
        }
        if matches!(
            outcome,
            crate::session::ExchangeOutcome::Complete | crate::session::ExchangeOutcome::Unknown
        ) && self.collection.is_none()
            && exchange.has_running_background_terminals()
        {
            self.phase = FinalizationPhase::WaitingBackgroundTerminal;
            return Ok(ExchangeAction::Wait);
        }

        let blocked = active.tools_blocked();
        let exchange = active.record_mut();
        self.closing_outcome = Some(outcome);
        // A cancelled follow-up can change the final outcome without replacing the
        // original finalization event that authorized the repair.
        if exchange.state() != ExchangeState::Finalizing
            || !matches!(
                outcome,
                crate::session::ExchangeOutcome::Cancelled
                    | crate::session::ExchangeOutcome::Interrupted
            )
        {
            exchange.begin_finalization(outcome, live.clock.now_ms())?;
        }
        if outcome == crate::session::ExchangeOutcome::Cancelled && blocked {
            active.close_tool_gate();
            checkpoint.take();
            active.record_mut().finalization_error = None;
            self.phase = FinalizationPhase::PrepareFinalResponse;
            return Ok(ExchangeAction::Wait);
        }
        if checkpoint.is_some() {
            self.phase = FinalizationPhase::InitialCheckpoint;
            return Ok(ExchangeAction::Wait);
        }
        self.begin_final_response(exchange)
    }

    fn finish_waiting_turn(&mut self, patch: TimelineChange) -> Result<ExchangeAction> {
        self.events.extend(patch.document_event()?);
        self.phase = FinalizationPhase::PrepareFinalResponse;
        Ok(ExchangeAction::Wait)
    }

    /// Commit the completed initial barrier before starting final capture.
    pub(super) fn initial_checkpoint_completed(
        &mut self,
        live: &mut Session,
        active: &mut ActiveExchange,
        result: Result<crate::session::checkpoints::CheckpointRecord>,
    ) -> Result<ExchangeAction> {
        // Baseline capture races native completion and editor updates. Consume its
        // result immediately even when finalization has not reached its waiting phase.
        let waiting = self.phase == FinalizationPhase::InitialCheckpoint;
        live.save_active_checkpoint(active, result)?;
        if !waiting {
            return Ok(ExchangeAction::Wait);
        }
        if matches!(self.outcome, Err(ProviderError::Cancelled))
            && self.collection == Some(StopReason::Pause)
        {
            return self.settle_collected_restart(live, active);
        }
        self.begin_final_response(active.record())
    }

    /// Keep the original checkpoint and exchange open for the new configuration.
    fn settle_collected_restart(
        &mut self,
        live: &mut Session,
        active: &mut ActiveExchange,
    ) -> Result<ExchangeAction> {
        let now_ms = live.clock.now_ms();
        let exchange = active.record_mut();
        exchange.pause_for_restart(now_ms)?;
        live.store.save_restart_pause(exchange, now_ms)?;
        if let Some(replaced) = exchange.turn.len().checked_sub(1) {
            exchange.retire_responses_through(replaced);
            let patch = live.update_shared_exchange(active.shared_mut())?;
            self.events.extend(patch.document_event()?);
        }
        live.save_turn_metadata()?;
        self.phase = FinalizationPhase::PrepareFinalResponse;
        Ok(ExchangeAction::Wait)
    }

    fn begin_final_response(&mut self, exchange: &Exchange) -> Result<ExchangeAction> {
        exchange
            .finalization_outcome()
            .context("exchange has no finalization outcome")?;
        self.phase = FinalizationPhase::PrepareFinalResponse;
        Ok(ExchangeAction::Wait)
    }

    pub(super) fn record_final_checkpoint(
        &mut self,
        live: &mut Session,
        exchange: &mut Exchange,
        result: Result<checkpoint_settlement::FinalCheckpointResult>,
    ) -> Result<()> {
        use checkpoint_settlement::FinalCheckpointCommit;

        crate::error::ensure!(
            self.phase == FinalizationPhase::SettlementCheckpoint,
            "unexpected final checkpoint"
        );
        let unavailable = match result {
            Ok(capture) => {
                self.closing_checkpoint =
                    live.stage_final_checkpoint(exchange, capture)?;
                self.closing_checkpoint
                    .is_none()
                    .then_some(FinalCheckpointCommit::Stale)
            }
            Err(error) => Some(FinalCheckpointCommit::Unavailable(
                crate::error::display_error_chain(&error),
            )),
        };
        if let Some(reason) = unavailable.and_then(FinalCheckpointCommit::unavailable_reason) {
            exchange.finalization_error = Some(reason);
        }
        self.phase = FinalizationPhase::FinalDrain;
        Ok(())
    }

    /// Start the native commit once turn mutations and their notifications have settled.
    pub(super) fn begin_acknowledgment(&mut self) -> Result<()> {
        crate::error::ensure!(
            self.phase == FinalizationPhase::FinalDrain,
            "the last editor updates are still pending"
        );
        self.settlement.validate_mutations()?;
        crate::error::ensure!(
            self.reply.is_some(),
            "request response was not prepared before settlement"
        );
        self.phase = FinalizationPhase::AcknowledgingTurn;
        Ok(())
    }

    pub(super) fn apply_acknowledgment(
        &mut self,
        engine: Arc<crate::session::provider::threads::ThreadHandle>,
        scope: crate::session::provider::InvocationScope,
        result: Result<(), crate::session::provider::threads::SettlementError>,
    ) -> Result<ExchangeAction> {
        use crate::session::provider::threads::SettlementError;
        crate::error::ensure!(
            self.phase == FinalizationPhase::AcknowledgingTurn,
            "unexpected settlement acknowledgment"
        );
        match result {
            Ok(()) => {
                self.phase = FinalizationPhase::Complete;
                Ok(ExchangeAction::Wait)
            }
            Err(SettlementError::Stale) => {
                let checkout = self.settlement.checkout()?;
                self.phase = FinalizationPhase::RefreshSettlement;
                Ok(ExchangeAction::Run(ExchangeJob::SettlementRefresh {
                    engine,
                    scope,
                    checkout,
                }))
            }
            Err(error) => Err(error.into()),
        }
    }

    pub(super) fn is_complete(&self) -> bool {
        self.phase == FinalizationPhase::Complete
    }

    /// Restore the newer ticket before rerunning host effects and prerequisites.
    pub(super) fn settlement_refreshed(
        &mut self,
        mut checkout: crate::session::provider::threads::SettlementCheckout,
        ready: Result<crate::session::provider::threads::NativeReady, ProviderError>,
    ) -> Result<()> {
        crate::error::ensure!(
            self.phase == FinalizationPhase::RefreshSettlement,
            "unexpected settlement readiness"
        );
        let ready = ready?;
        checkout.replace(ready.ticket);
        self.settlement.set_batches(ready.batches)?;
        self.outcome = match (ready.outcome, &self.question_override) {
            (Ok(mut output), Some(override_output)) => {
                output.merge_native(override_output.native.clone());
                Ok(output)
            }
            (Err(ProviderError::Cancelled), Some(question)) => {
                Ok(self.settlement.interrupted_report(question.clone())?)
            }
            (outcome, _) => outcome,
        };
        self.staged = None;
        self.goal_waiting_questions = false;
        self.closing_checkpoint = None;
        self.closing_outcome = None;
        self.waiting_for_checks = false;
        self.reply = None;

        self.revalidate_exchange = true;
        self.phase = FinalizationPhase::ApplyReport;
        Ok(())
    }
}
