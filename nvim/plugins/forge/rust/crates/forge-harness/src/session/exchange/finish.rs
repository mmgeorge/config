//! Settle provider turns after the provider returns its result.

mod close;
mod goal;
mod response;
use super::*;
use crate::session::provider::threads::{SettlementCell, TurnMutationId, TurnMutationKind};
mod finalization;

pub(crate) use finalization::ExchangeFinish;
pub(super) use finalization::FinalizationPhase;

impl Session {
    /// Preserve a definite failed native result independently from its recorded terminal intent.
    pub(super) fn reject_terminal_requests(
        &mut self,
        exchange: &Exchange,
        stream: &ProviderStream,
        reason: &str,
    ) -> Result<()> {
        self.review_approval_reject(&exchange.id, reason)?;
        if let Some(pending) = &stream.pending_execution_phase {
            self.store
                .reject_terminal_request(&self.info.id, pending.request_id(), reason)?;
        }
        for batch in stream.settlement.batches()? {
            if let Some(goal_request) = &batch.report().goal_request {
                self.store.reject_terminal_request(
                    &self.info.id,
                    &goal_request.request_id,
                    reason,
                )?;
            }
        }
        Ok(())
    }

    pub(super) fn resume_retry(
        &mut self,
        active: &mut ActiveExchange,
        stream: &mut ProviderStream,
    ) -> Result<ExchangeAction> {
        if self
            .view.questions
            .snapshot()
            .required_in_exchange(&active.record().id)
        {
            return Ok(ExchangeAction::Wait);
        }
        self.restore_question_state(active.record_mut())?;
        let finalization = stream
            .finalization
            .as_mut()
            .context("finalization is missing")?;
        finalization.revalidate_exchange = true;
        finalization.phase = FinalizationPhase::ApplyReport;
        Ok(ExchangeAction::Wait)
    }

    /// Recheck the preceding result before sending a prompt that lost its send permit.
    pub(super) fn refresh_before_retry(
        &mut self,
        stream: &mut ProviderStream,
        start: &mut InputStart,
    ) -> Result<ExchangeAction> {
        let checkout = stream.settlement.checkout()?;
        let ticket = checkout
            .ticket()
            .context("prompt retry has no settlement ticket")?;
        if stream.finalization.is_none() {
            let submission = start.take_submission()?;
            let events = std::mem::take(&mut start.events);
            stream.finalization = Some(ExchangeFinish::new(
                submission,
                stream.prompt.request.mode,
                events,
                Ok(TurnReport::default()),
                stream.settlement.clone(),
                None,
                stream.collection,
            ));
        }
        let finalization = stream
            .finalization
            .as_mut()
            .context("finalization was not initialized")?;
        finalization.phase = FinalizationPhase::RefreshSettlement;
        ticket.retire_for_refresh();
        let engine = stream.engine.clone();
        let scope = stream.scope.clone();
        Ok(ExchangeAction::Run(ExchangeJob::SettlementRefresh {
            engine,
            scope,
            checkout,
        }))
    }

    /// Advance finalization when a job finishes or the next phase can start.
    pub(super) fn finish_exchange(
        &mut self,
        active: &mut ActiveExchange,
        stream: &mut ProviderStream,
        start: &mut InputStart,
        signal: ExchangeEvent,
    ) -> Result<ExchangeAction> {
        let finalization = stream
            .finalization
            .as_mut()
            .context("finalization is missing")?;
        match signal {
            ExchangeEvent::ApplyTurnReport => {
                self.apply_report(active, stream, start)
            }
            ExchangeEvent::PlanSubmissionCompleted(result) => self.apply_plan_submission(
                finalization,
                active.record_mut(),
                &stream.scope,
                stream.task.as_mut(),
                result,
            ),
            ExchangeEvent::MutationSent { id, result, .. } => {
                result?;
                match id.kind {
                    TurnMutationKind::GoalEvidence => seal_host_mutations(self, finalization),
                    TurnMutationKind::PlanSubmit => self.finish_plan_submission(finalization),
                    TurnMutationKind::FileChange => {
                        crate::error::bail!("file updates must finish before turn settlement")
                    }
                }
            }
            ExchangeEvent::GoalProgressCompleted(result) => goal::commit_workspace_progress(
                self,
                finalization,
                active.record(),
                (*result)?,
            ),
            ExchangeEvent::ExecutionProgressCompleted(result) => {
                let task_progress::ExecutionProgressResult { progress, permit, guard } = (*result)?;
                goal::commit_execution_progress(
                    self,
                    finalization,
                    active.record(),
                    permit,
                    guard,
                    Some(progress),
                )
            }
            ExchangeEvent::UpdatesDrained => {
                response::updates_sent(self, active, stream, start)
            }
            ExchangeEvent::AnswersSent { result, prompt } => {
                result?;
                response::answers_sent(self, stream, start, *prompt)
            }
            ExchangeEvent::FinalizeResponseRequested => {
                response::prepare(self, active, stream, start)
            }
            ExchangeEvent::ResumeStaleRequested => {
                self.retry_prompt(active.record(), stream)
            }
            ExchangeEvent::ResponseSent { result, pinned_diff } => {
                response::reply_sent(self, finalization, result.map(drop), pinned_diff)
            }
            ExchangeEvent::Checkpoint(result) => {
                stream.checkpoint.take();
                finalization.initial_checkpoint_completed(self, active, result)
            }
            ExchangeEvent::FinalCheckpoint(result) => {
                finalization.record_final_checkpoint(
                    self,
                    active.record_mut(),
                    result,
                )?;
                response::updates_sent(self, active, stream, start)
            }
            ExchangeEvent::TurnAcknowledged(result) => {
                close::turn_acknowledged(self, active, stream, start, result)
            }
            ExchangeEvent::SettlementReady { checkout, ready } => {
                finalization.settlement_refreshed(checkout, *ready)?;
                stream.drain_events()?;
                Ok(ExchangeAction::Wait)
            }
            _ => crate::error::bail!("unexpected finalization signal"),
        }
    }

    /// Apply the provider report before recording task progress or closing the exchange.
    fn apply_report(
        &mut self,
        active: &mut ActiveExchange,
        stream: &mut ProviderStream,
        start: &mut InputStart,
    ) -> Result<ExchangeAction> {
        let finalization = stream
            .finalization
            .as_mut()
            .context("finalization is missing")?;
        if finalization.revalidate_exchange {
            let latest = self
                .current_exchange()?
                .context("settlement exchange disappeared")?;
            crate::error::ensure!(
                latest.id == active.record().id,
                "settlement exchange was superseded"
            );
            crate::error::ensure!(
                active.record().state() != ExchangeState::Complete,
                "settlement cannot reopen a completed exchange"
            );
            finalization.revalidate_exchange = false;
        }
        let mut output = turn_report(self, finalization, &stream.prompt.request)?;
        if output.goal_request.is_some()
            && (finalization.outcome.is_err()
                || !crate::session::tasks::latest_turn_completed_normally(
                    active.record(),
                )
                || active.record().requires_user_input())
        {
            output.goal_request.take();
            finalization.goal_request_rejected = true;
        }
        let staged = self.apply_turn_result(
            active.record_mut(),
            output,
            finalization.mode,
            stream.task.as_ref().map(|task| &task.permit),
            &finalization.settlement,
        )?;
        if staged.output.goal_request.is_some()
            && self.question_discussion
            && !self.view.questions.snapshot().required_pending()
            && let Some(discussion) = start.question_discussion.take()
        {
            self.finish_question_discussion(discussion)?;
        }
        let no_task_updates = staged.expected_mutations.is_empty()
            && staged.output.plan_submit.is_none()
            && staged.output.goal_request.is_none();
        let interaction = active.record();
        if no_task_updates
            && (matches!(staged.mode, PromptMode::Plan | PromptMode::PlanDiscussion)
                || (staged.mode == PromptMode::Chat
                    && stream.task.is_none()
                    && interaction.elicitation().is_none()
                    && !interaction.awaiting_input()
                    && self.tasks.current()?.is_none()))
        {
            save_metadata_and_seal(self, &finalization.settlement, &staged.expected_mutations)?;
            finalization.staged = Some(staged);
            return finalization.wait_for_updates();
        }
        finalization.staged = Some(staged);
        if let Some(action) = self.schedule_plan_submission(finalization, stream.task.as_ref())? {
            return Ok(action);
        }
        goal::schedule_progress(self, finalization, active.record(), stream.task.as_ref())
    }

    /// Schedule the terminal plan revision for the current planning task.
    fn schedule_plan_submission(
        &self,
        finalization: &mut ExchangeFinish,
        prompt: Option<&PromptTask>,
    ) -> Result<Option<ExchangeAction>> {
        let staged = finalization
            .staged
            .as_mut()
            .context("turn report was not applied")?;
        let Some(request) = staged.output.plan_submit.take() else {
            return Ok(None);
        };
        let id = staged
            .mutation_id(TurnMutationKind::PlanSubmit)
            .context("plan submission has no batch provenance")?;
        let task = prompt.context("plan submission has no task")?;
        task.permit.validate(self.tasks.current()?.as_ref())?;
        let job = plan_submission::PlanSubmissionJob {
            store: self.view.plan_file.clone(),
            session_id: self.info.id.clone(),
            workspace: PathBuf::from(&self.info.workspace),
            plan: self.current_plan()?,
            request,
            id,
            cell: finalization.settlement.clone(),
            tasks: self.tasks.clone(),
            permit: task.permit.clone(),
        };
        Ok(Some(ExchangeAction::Run(
            ExchangeJob::PlanSubmission(Box::new(job)),
        )))
    }

    /// Save the plan revision and send its review state to the editor.
    fn apply_plan_submission(
        &mut self,
        finalization: &mut ExchangeFinish,
        exchange: &mut Exchange,
        scope: &provider::InvocationScope,
        prompt: Option<&mut PromptTask>,
        result: Result<plan_submission::PlanSubmissionResult>,
    ) -> Result<ExchangeAction> {
        let id = finalization.staged.as_ref()
            .and_then(|report| report.mutation_id(TurnMutationKind::PlanSubmit))
            .context("plan submission is missing")?;
        let task = prompt.context("plan submission has no task")?;
        let events = self.commit_plan_submission(
            exchange,
            scope,
            &task.permit,
            task.entry_id.as_ref(),
            result?,
        )?;
        let current = self.tasks.current()?.context("planning task disappeared")?;
        task.permit.validate_turn(Some(&current))?;
        task.permit = current.permit();
        if !finalization.settlement.mutation_published(id)? {
            return send_task_update(self, finalization, id, events);
        }
        self.finish_plan_submission(finalization)
    }

    /// Seal turn mutations after sending the plan updates.
    fn finish_plan_submission(
        &mut self,
        finalization: &mut ExchangeFinish,
    ) -> Result<ExchangeAction> {
        let staged = finalization
            .staged
            .as_ref()
            .context("turn report was not applied")?;
        if staged.output.goal_request.is_some() {
            return Ok(ExchangeAction::Wait);
        }
        let task = self
            .tasks
            .current()?
            .context("planning task disappeared")?;
        crate::error::ensure!(
            task.kind() == crate::task::TaskKind::Plan,
            "plan submission task changed"
        );
        seal_host_mutations(self, finalization)
    }

    /// Read the plan selected by the current planning task.
    pub(super) fn current_plan(&self) -> Result<PlanRecord> {
        self.view
            .session_cache
            .runtime()?
            .active_plan()
            .cloned()
            .context("planning turn has no active canonical plan")
    }

    /// Resume deferred goal evidence only after required questions have resolved.
    pub(super) fn resume_goal(
        &mut self,
        active: &mut ActiveExchange,
        stream: &mut ProviderStream,
        start: &mut InputStart,
    ) -> Result<ExchangeAction> {
        let finalization = stream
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
        self.restore_question_state(active.record_mut())?;
        let snapshot = self.view.questions.snapshot();
        if snapshot.required_pending()
            || snapshot.required_in_exchange(&active.record().id)
            || active.record().awaiting_input()
            || self.question_discussion
        {
            stream.question_enabled = true;
            return Ok(ExchangeAction::Wait);
        }
        finalization.goal_waiting_questions = false;
        goal::schedule_progress(self, finalization, active.record(), stream.task.as_ref())
    }

    /// Restore the two fields changed by a question while the turn was waiting.
    fn restore_question_state(
        &self,
        exchange: &mut crate::session::Exchange,
    ) -> Result<()> {
        let timeline = crate::session::SessionTimeline::lock(&self.view.timeline)?;
        if let Some(current) = timeline.exchange(&exchange.id) {
            exchange.set_elicitation(current.elicitation().cloned());
            exchange.set_awaiting_input(current.awaiting_input());
        }
        Ok(())
    }
}

fn turn_report(
    session: &Session,
    finalization: &ExchangeFinish,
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

fn send_task_update(
    session: &mut Session,
    finalization: &ExchangeFinish,
    id: TurnMutationId,
    events: Vec<SessionEvent>,
) -> Result<ExchangeAction> {
    let pending_updates = session.pending_updates_with_events(Vec::new(), events)?;
    Ok(ExchangeAction::Run(ExchangeJob::SendMutation {
        cell: finalization.settlement.clone(),
        id,
        updates: pending_updates,
    }))
}

fn seal_host_mutations(
    session: &mut Session,
    finalization: &mut ExchangeFinish,
) -> Result<ExchangeAction> {
    let staged = finalization
        .staged
        .as_ref()
        .context("turn report was not applied")?;
    save_metadata_and_seal(session, &finalization.settlement, &staged.expected_mutations)?;
    finalization.wait_for_updates()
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
