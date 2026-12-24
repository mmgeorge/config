//! Settle foreground turns after the provider returns its result.

mod continuation;
mod exchange_close;
mod goal;
mod plan;
mod response;
use super::*;
use crate::session::provider::threads::{SettlementCell, TurnMutationId, TurnMutationKind};
mod finalization;

pub(crate) use finalization::ForegroundFinalization;
pub(super) use finalization::FinalizationPhase;

impl Session {
    /// Preserve a definite failed native result independently from its recorded terminal intent.
    pub(super) fn reject_terminal_requests(
        &mut self,
        transaction: &RunningTurn,
        reason: &str,
    ) -> Result<()> {
        self.review_approval_reject(&transaction.context.exchange.record().id, reason)?;
        if let Some(pending) = &transaction.pending_execution_phase {
            self.store
                .reject_terminal_request(&self.info.id, pending.request_id(), reason)?;
        }
        for batch in transaction.settlement.batches()? {
            if let Some(control) = &batch.report().goal_control {
                self.store.reject_terminal_request(
                    &self.info.id,
                    &control.request_id,
                    reason,
                )?;
            }
        }
        Ok(())
    }

    pub(crate) fn stale_continuation_waits_for_question(&self, foreground: &ForegroundTurn) -> bool {
        matches!(foreground, ForegroundTurn::Active { phase: TurnPhase::Finalizing, transaction, .. }
            if transaction.finalization.as_ref().is_some_and(|finalization| finalization.phase == FinalizationPhase::WaitingStaleQuestion))
    }

    pub(crate) fn resume_stale_after_question(
        &mut self,
        foreground: &mut ForegroundTurn,
    ) -> Result<ForegroundAction> {
        let ForegroundTurn::Active { phase: TurnPhase::Finalizing, transaction, .. } = foreground else {
            crate::error::bail!("stale continuation question has no finalizing turn");
        };
        if self
            .observer.questions
            .snapshot()
            .required_in_exchange(&transaction.context.exchange.record().id)
        {
            return Ok(ForegroundAction::Wait);
        }
        self.restore_question_state(transaction.context.exchange.record_mut())?;
        let finalization = transaction
            .finalization
            .as_mut()
            .context("finalization is missing")?;
        finalization.revalidate_exchange = true;
        finalization.phase = FinalizationPhase::ApplyReport;
        Ok(ForegroundAction::Wait)
    }

    /// Refresh host prerequisites before retrying a continuation that was never sent.
    pub(crate) fn refresh_stale_continuation(
        &mut self,
        foreground: &mut ForegroundTurn,
        pending: PendingContinuation,
    ) -> Result<ForegroundAction> {
        let ForegroundTurn::Active {
            phase: phase @ TurnPhase::Running,
            transaction,
            start,
        } = foreground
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
            let submission = start.take_submission()?;
            let events = std::mem::take(&mut start.events);
            transaction.finalization = Some(ForegroundFinalization::new(
                submission,
                transaction.mode,
                events,
                Ok(TurnReport::default()),
                transaction.settlement.clone(),
                None,
                transaction.collection,
            ));
        }
        let finalization = transaction
            .finalization
            .as_mut()
            .context("finalization was not initialized")?;
        finalization.pending_stale_continuation = Some(pending);
        finalization.phase = FinalizationPhase::RefreshSettlement;
        ticket.retire_for_refresh();
        let engine = transaction.engine.clone();
        let scope = transaction.context.scope.clone();
        *phase = TurnPhase::Finalizing;
        Ok(ForegroundAction::Run(ForegroundJob::SettlementRefresh {
            engine,
            scope,
            checkout,
        }))
    }

    /// Advance finalization when a job finishes or the next phase can start.
    pub(crate) fn step_foreground_finalization(
        &mut self,
        foreground: &mut ForegroundTurn,
        signal: ForegroundSignal,
    ) -> Result<ForegroundAction> {
        let ForegroundTurn::Active {
            phase: phase @ TurnPhase::Finalizing,
            transaction,
            start,
        } = foreground
        else {
            crate::error::bail!("foreground turn is not finalizing");
        };
        let finalization = transaction
            .finalization
            .as_mut()
            .context("finalization is missing")?;
        match signal {
            ForegroundSignal::ApplyTurnReport => {
                self.apply_foreground_turn_report(transaction, start)
            }
            ForegroundSignal::PlanSubmissionCompleted(result) => plan::commit_submission(
                self,
                finalization,
                &mut transaction.context,
                result,
            ),
            ForegroundSignal::Published(TurnPublication::Mutation { id, .. }, result) => {
                result?;
                match id.kind {
                    TurnMutationKind::GoalEvidence => seal_host_mutations(self, finalization),
                    TurnMutationKind::PlanSubmit => plan::finish_submission(self, finalization),
                    TurnMutationKind::FileChange => {
                        crate::error::bail!("file updates must finish before turn settlement")
                    }
                }
            }
            ForegroundSignal::GoalProgressCompleted(result) => goal::commit_workspace_progress(
                self,
                finalization,
                transaction.context.exchange.record(),
                (*result)?,
            ),
            ForegroundSignal::ExecutionProgressCompleted(result) => {
                let task_progress::ExecutionProgressResult { progress, permit, guard } = (*result)?;
                goal::commit_execution_progress(
                    self,
                    finalization,
                    transaction.context.exchange.record(),
                    permit,
                    guard,
                    Some(progress),
                )
            }
            ForegroundSignal::PublicationDrained => {
                response::publication_drained(self, transaction, start)
            }
            ForegroundSignal::Published(TurnPublication::Clarification, result) => {
                continuation::clarification_published(self, phase, transaction, start, result)
            }
            ForegroundSignal::FinalizeResponseRequested => {
                response::prepare(self, transaction, start)
            }
            ForegroundSignal::ResumeStaleRequested => {
                continuation::resume_stale(self, phase, transaction)
            }
            ForegroundSignal::Published(TurnPublication::FinalResponse(pinned_diff), result) => {
                response::published(self, finalization, result, pinned_diff)
            }
            ForegroundSignal::Checkpoint(result) => finalization.initial_checkpoint_completed(
                self,
                transaction.context.runtime.as_mut().context("finalization runtime is missing")?,
                &mut transaction.context.exchange,
                result,
            ),
            ForegroundSignal::FinalCheckpoint(result) => {
                finalization.record_final_checkpoint(
                    self,
                    transaction.context.exchange.record_mut(),
                    result,
                )?;
                response::publication_drained(self, transaction, start)
            }
            ForegroundSignal::TurnAcknowledged(result) => {
                exchange_close::turn_acknowledged(self, foreground, result)
            }
            ForegroundSignal::SettlementReady { checkout, ready } => {
                finalization.settlement_refreshed(checkout, *ready)?;
                self.collect_foreground_observations(transaction)?;
                Ok(ForegroundAction::Wait)
            }
            _ => crate::error::bail!("unexpected finalization signal"),
        }
    }

    /// Apply the provider report before recording task progress or closing the exchange.
    fn apply_foreground_turn_report(
        &mut self,
        transaction: &mut RunningTurn,
        start: &mut TurnStart,
    ) -> Result<ForegroundAction> {
        let finalization = transaction
            .finalization
            .as_mut()
            .context("finalization is missing")?;
        if finalization.revalidate_exchange {
            let latest = self
                .current_exchange()?
                .context("settlement exchange disappeared")?;
            crate::error::ensure!(
                latest.id == transaction.context.exchange.record().id,
                "settlement exchange was superseded"
            );
            crate::error::ensure!(
                transaction.context.exchange.record().state() != ExchangeState::Complete,
                "settlement cannot reopen a completed exchange"
            );
            finalization.revalidate_exchange = false;
        }
        let mut output = turn_report(self, finalization, &transaction.request)?;
        if output.goal_control.is_some()
            && (finalization.outcome.is_err()
                || !crate::session::tasks::latest_turn_completed_normally(
                    transaction.context.exchange.record(),
                )
                || transaction.context.exchange.record().requires_explicit_continuation())
        {
            output.goal_control.take();
            finalization.goal_request_rejected = true;
        }
        let staged = self.apply_turn_result(
            transaction.context.exchange.record_mut(),
            output,
            finalization.mode,
            transaction.context.task.as_ref().map(|task| &task.permit),
            &finalization.settlement,
        )?;
        if staged.output.goal_control.is_some()
            && self.question_discussion
            && !self.observer.questions.snapshot().required_pending()
            && let Some(discussion) = start.question_discussion.take()
        {
            self.finish_question_discussion(discussion)?;
        }
        let without_controls = staged.expected_mutations.is_empty()
            && staged.output.plan_submit.is_none()
            && staged.output.goal_control.is_none();
        let interaction = transaction.context.exchange.record();
        if without_controls
            && (matches!(staged.mode, PromptMode::Plan | PromptMode::PlanDiscussion)
                || (staged.mode == PromptMode::Chat
                    && transaction.context.task.is_none()
                    && interaction.elicitation().is_none()
                    && !interaction.awaiting_input()
                    && self.tasks.current()?.is_none()))
        {
            save_metadata_and_seal(self, &finalization.settlement, &staged.expected_mutations)?;
            finalization.staged = Some(staged);
            return finalization.wait_for_publications();
        }
        finalization.staged = Some(staged);
        if let Some(action) = plan::schedule_submission(self, finalization, &transaction.context)? {
            return Ok(action);
        }
        goal::schedule_progress(self, finalization, &transaction.context)
    }

    /// Read the plan selected by the current planning task.
    pub(super) fn foreground_plan(&self) -> Result<PlanRecord> {
        self.observer
            .session_cache
            .runtime()?
            .active_plan()
            .cloned()
            .context("planning turn has no active canonical plan")
    }

    /// Resume deferred goal evidence only after required questions have resolved.
    pub(crate) fn resume_foreground_goal_after_question(
        &mut self,
        foreground: &mut ForegroundTurn,
    ) -> Result<ForegroundAction> {
        let ForegroundTurn::Active {
            phase: TurnPhase::Finalizing,
            transaction,
            start,
        } = foreground
        else {
            crate::error::bail!("goal evidence has no finalizing turn");
        };
        let finalization = transaction
            .finalization
            .as_mut()
            .context("finalization is missing")?;
        crate::error::ensure!(
            finalization.goal_waiting_questions,
            "goal evidence is not waiting for questions"
        );
        if let Some(discussion) = start.question_discussion.take() {
            self.finish_question_discussion(discussion)?;
        }
        self.restore_question_state(transaction.context.exchange.record_mut())?;
        let snapshot = self.observer.questions.snapshot();
        if snapshot.required_pending()
            || snapshot.required_in_exchange(&transaction.context.exchange.record().id)
            || transaction.context.exchange.record().awaiting_input()
            || self.question_discussion
        {
            transaction.question_enabled = true;
            return Ok(ForegroundAction::Wait);
        }
        finalization.goal_waiting_questions = false;
        goal::schedule_progress(self, finalization, &transaction.context)
    }
}

fn turn_report(
    session: &Session,
    finalization: &ForegroundFinalization,
    request: &ProviderRequest,
) -> Result<TurnReport> {
    let report = match &finalization.outcome {
        Ok(output) => output.clone(),
        Err(ProviderError::Cancelled | ProviderError::Interrupted) => {
            let native = crate::session::provider::TurnMetadata {
                provider_session_id: session
                    .info
                    .provider_session_id
                    .clone()
                    .map(TryInto::try_into)
                    .transpose()?
                    .or_else(|| request.provider_session_id.clone()),
                capability: session.capability.clone(),
                ..Default::default()
            };
            finalization.settlement.interrupted_report(TurnReport {
                native,
                ..Default::default()
            })?
        }
        Err(error) => {
            return Err(crate::HarnessError::from(error.clone())
                .context("provider failed before the session could apply the turn"));
        }
    };
    Ok(report)
}

fn publish_task_update(
    session: &mut Session,
    finalization: &ForegroundFinalization,
    id: TurnMutationId,
    events: Vec<SessionEvent>,
) -> Result<ForegroundAction> {
    let pending_updates = session.pending_updates_with_events(Vec::new(), events)?;
    Ok(ForegroundAction::Run(ForegroundJob::Publish(
        TurnPublication::Mutation { cell: finalization.settlement.clone(), id },
        pending_updates,
    )))
}

fn seal_host_mutations(
    session: &mut Session,
    finalization: &mut ForegroundFinalization,
) -> Result<ForegroundAction> {
    let staged = finalization
        .staged
        .as_ref()
        .context("turn report was not applied")?;
    save_metadata_and_seal(session, &finalization.settlement, &staged.expected_mutations)?;
    finalization.wait_for_publications()
}

fn save_metadata_and_seal(
    session: &mut Session,
    settlement: &SettlementCell,
    expected: &[TurnMutationId],
) -> Result<()> {
    session.save_turn_metadata()?;
    settlement.seal_mutations(expected)?;
    Ok(())
}

#[cfg(test)]
mod tests;
