//! Finish a provider turn: record its report, then continue, wait or close the exchange.

mod close;
mod goal;
mod plan;
mod response;

use super::*;
use crate::session::ExchangeOutcome;
use crate::session::provider::threads::{SettlementCell, SettlementError, TurnMutationId};
use session_changes::SessionChanges;

/// The provider's result while the session applies it.
pub(crate) struct FinishedTurn {
    outcome: Result<TurnReport, ProviderError>,
    staged: Option<Box<turn_report::PendingTurnActions>>,
    goal_request_rejected: bool,
    /// The turn cannot continue until the user answers.
    pub(super) waiting_for_answer: bool,
    /// The exchange stays open for check results.
    waiting_for_checks: bool,
    closing_checkpoint: Option<checkpoint_settlement::FinalCheckpointResult>,
    /// Keep a newer provider result from repeating work done for the previous one.
    input_finished: bool,
}

impl FinishedTurn {
    pub(super) fn new(outcome: Result<TurnReport, ProviderError>) -> Box<Self> {
        Box::new(Self {
            outcome,
            staged: None,
            goal_request_rejected: false,
            waiting_for_answer: false,
            waiting_for_checks: false,
            closing_checkpoint: None,
            input_finished: false,
        })
    }

    /// Replace the result and discard everything derived from the previous one.
    fn replace_outcome(&mut self, outcome: Result<TurnReport, ProviderError>) {
        self.outcome = outcome;
        self.staged = None;
        self.goal_request_rejected = false;
        self.waiting_for_answer = false;
        self.waiting_for_checks = false;
        self.closing_checkpoint = None;
    }
}

/// Work to do after the provider replies.
pub(crate) struct TurnFinish {
    /// Show the paused clock before slow work delays the reply.
    pub(super) paused: Option<PendingUpdates>,
    /// The prompt lost its send permit to a newer result of the preceding turn.
    pub(super) resend: bool,
}

/// What the exchange does once its turn is recorded.
enum NextStep {
    /// Stay open for an answer or a check result.
    Wait,
    /// Stay open for the turn that a configuration change will restart.
    Restart,
    Close,
}

/// Decide whether a prompt that lost its send permit can go out again.
enum Resend {
    Sent,
    Cancelled,
    /// The preceding result ends this turn instead.
    Finish,
}

/// The state a finishing step reads and changes.
struct Finishing<'a> {
    active: &'a mut ActiveExchange,
    running: &'a mut RunningTurn,
    input: &'a mut Input,
    finished: &'a mut FinishedTurn,
    ending: &'a mut Option<InputEnding>,
}

/// Record the turn, then resend its prompt, keep the exchange open or close it.
///
/// A provider result that arrives before the acknowledgment replaces this one, so the
/// steps repeat until the provider accepts the acknowledgment.
pub(super) async fn finish_turn(session: &SessionChanges, finish: TurnFinish) -> Result<()> {
    if let Some(paused) = finish.paused {
        session.send(paused).await?;
    }
    let mut resend = finish.resend;
    if resend {
        read_newer_result(session, true).await?;
    }
    loop {
        record_report(session).await?;
        flush_updates(session).await?;
        session.finish(Session::record_turn_progress).await?;
        if std::mem::take(&mut resend) {
            match session.finish(Session::resend_prompt).await? {
                Resend::Sent => return Ok(()),
                Resend::Cancelled => continue,
                Resend::Finish => {}
            }
        }

        let next = session.finish_when(Session::next_step).await?;
        if !matches!(next, NextStep::Wait) {
            save_opening_baseline(session).await?;
        }
        if matches!(next, NextStep::Restart) {
            session.finish(Session::pause_for_restarted_turn).await?;
        }
        response::send_reply(session).await?;
        if matches!(next, NextStep::Close) {
            capture_closing_checkpoint(session).await?;
        }

        let acknowledgment = session.finish(response::prepare_acknowledgment).await?;
        match acknowledgment.run().await {
            Ok(()) => return session.finish(close::end_turn).await,
            Err(SettlementError::Stale) => read_newer_result(session, false).await?,
            Err(error) => return Err(error.into()),
        }
    }
}

/// Apply the report, then record what the turn achieved for its task.
async fn record_report(session: &SessionChanges) -> Result<()> {
    session.finish(Session::apply_report).await?;
    let step = session.finish_when(goal::next_report_step).await?;
    goal::finish_report(session, step).await
}

async fn flush_updates(session: &SessionChanges) -> Result<()> {
    let updates = session
        .apply(|session, _| session.pending_updates(Vec::new()))
        .await?;
    session.send(updates).await
}

/// Tools wait for the opening checkpoint, so it must finish before the turn can end.
async fn save_opening_baseline(session: &SessionChanges) -> Result<()> {
    let baseline = session
        .finish(|_, finishing| Ok(finishing.active.checkpoint.take()))
        .await?;
    let Some(baseline) = baseline else {
        return Ok(());
    };
    let checkpoint = baseline.finish().await;
    session
        .finish(move |session, finishing| {
            session.save_active_checkpoint(finishing.active, checkpoint)
        })
        .await
}

/// Capture again if a late event changes the exchange during the capture.
async fn capture_closing_checkpoint(session: &SessionChanges) -> Result<()> {
    while let Some(capture) = session.finish(Session::prepare_closing_checkpoint).await? {
        let checkpoint = capture.run().await;
        session
            .finish(move |session, finishing| {
                session.keep_closing_checkpoint(finishing, checkpoint)
            })
            .await?;
    }
    Ok(())
}

/// Wait for the provider's newer result and use it in place of the current one.
async fn read_newer_result(session: &SessionChanges, retire: bool) -> Result<()> {
    let (engine, scope, mut checkout) = session
        .finish(move |_, finishing| {
            let checkout = finishing.running.turn.settlement().checkout()?;
            if retire {
                checkout
                    .ticket()
                    .context("prompt retry has no settlement ticket")?
                    .retire_for_refresh();
            }
            Ok((
                finishing.running.turn.thread().clone(),
                finishing.running.turn.scope().clone(),
                checkout,
            ))
        })
        .await?;
    let ready = engine.wait_ready(scope).await?;
    session
        .finish(move |session, finishing| {
            checkout.replace(ready.ticket);
            finishing
                .running
                .turn
                .settlement()
                .set_batches(ready.batches)?;
            finishing.finished.replace_outcome(ready.outcome);
            session.check_exchange_is_current(finishing.active.record())
        })
        .await
}

impl SessionChanges {
    async fn finish<T: Send + 'static>(
        &self,
        change: impl FnOnce(&mut Session, &mut Finishing<'_>) -> Result<T> + Send + 'static,
    ) -> Result<T> {
        self.apply(move |session, request| session.with_finishing(request, change))
            .await
    }

    async fn finish_when<T: Send + 'static>(
        &self,
        mut change: impl FnMut(&mut Session, &mut Finishing<'_>) -> Result<Option<T>> + Send + 'static,
    ) -> Result<T> {
        self.wait_until(move |session, request| session.with_finishing(request, &mut change))
            .await
    }
}

impl Session {
    fn with_finishing<T>(
        &mut self,
        request: &mut InputRequest,
        change: impl FnOnce(&mut Self, &mut Finishing<'_>) -> Result<T>,
    ) -> Result<T> {
        let mut active = self
            .exchange
            .take()
            .context("the finished turn has no exchange")?;
        let result = (|| {
            let InputStage::Turn { running, finished } = &mut request.stage else {
                crate::error::bail!("the finished turn is missing");
            };
            let mut turn = finished.take().context("the turn has no result")?;
            let result = change(
                self,
                &mut Finishing {
                    active: &mut active,
                    running,
                    input: &mut request.input,
                    finished: &mut turn,
                    ending: &mut request.ending,
                },
            );
            // Resending the prompt starts another turn, which has no result yet.
            if !running.turn.is_active() {
                *finished = Some(turn);
            }
            result
        })();
        self.exchange = Some(active);

        result
    }

    fn check_exchange_is_current(&self, exchange: &Exchange) -> Result<()> {
        let latest = self
            .current_exchange()?
            .context("settlement exchange disappeared")?;
        crate::error::ensure!(
            latest.id == exchange.id,
            "settlement exchange was superseded"
        );
        crate::error::ensure!(
            exchange.state() != ExchangeState::Complete,
            "settlement cannot reopen a completed exchange"
        );
        Ok(())
    }

    /// Apply the provider report and stage the evidence it leaves for the task.
    fn apply_report(&mut self, finishing: &mut Finishing<'_>) -> Result<()> {
        let Finishing {
            active,
            running,
            input,
            finished,
            ..
        } = finishing;
        let mut output = turn_report(self, finished, running)?;
        if output.goal_request.is_some()
            && (finished.outcome.is_err()
                || !crate::session::tasks::latest_turn_completed_normally(active.record())
                || active.record().requires_user_input())
        {
            output.goal_request.take();
            finished.goal_request_rejected = true;
        }
        let mut staged = self.apply_turn_result(
            active.record_mut(),
            output,
            running.turn.prompt().mode,
            running.plan.task.as_ref().map(|task| &task.permit),
            running.turn.settlement(),
        )?;
        if staged.output.goal_request.is_some()
            && self.question_model.is_some()
            && !self.view.questions.snapshot().required_pending()
            && let Some(discussion) = input.question_discussion.take()
        {
            self.finish_question_discussion(discussion)?;
        }
        // The session applies a submission before its tool replies. Only a stopped turn can leave
        // one behind.
        crate::error::ensure!(
            staged.output.plan_submit.take().is_none() || finished.outcome.is_err(),
            "the turn finished with a plan submission that the session never applied"
        );
        finished.staged = Some(staged);
        Ok(())
    }

    /// Settle child agents and save planning progress once the report is visible.
    fn record_turn_progress(&mut self, finishing: &mut Finishing<'_>) -> Result<()> {
        finishing.running.turn.settlement().validate_mutations()?;
        if finishing.outcome() == ExchangeOutcome::Complete {
            self.record_planning_progress(finishing)?;
        }
        let events = self.retire_agents(&finishing.active.record().id)?;
        finishing.input.events.extend(events);
        Ok(())
    }

    /// Send the prompt again unless Stop or the preceding result ends the turn.
    fn resend_prompt(&mut self, finishing: &mut Finishing<'_>) -> Result<Resend> {
        let Finishing {
            active,
            running,
            finished,
            ..
        } = finishing;
        if running.turn.stopping() {
            running.turn.discard_retry();
            finished.replace_outcome(Err(ProviderError::Cancelled));
            return Ok(Resend::Cancelled);
        }
        let exchange_id = &active.record().id;
        if finished.outcome.is_err() || self.view.check_runner.has_pending_checks(exchange_id)? {
            return Ok(Resend::Finish);
        }
        self.check_exchange_is_current(active.record())?;
        running.turn.resend()?;
        running.questions.enabled = true;
        Ok(Resend::Sent)
    }

    /// Keep the exchange open while it still owes an answer, a check result or a restart.
    ///
    /// Return `None` while a background terminal from this turn is still running.
    fn next_step(&mut self, finishing: &mut Finishing<'_>) -> Result<Option<NextStep>> {
        let outcome = finishing.outcome();
        let Finishing {
            active,
            running,
            input,
            finished,
            ..
        } = finishing;
        if outcome == ExchangeOutcome::Interrupted && self.provider_runtime.provider.session_lost()
        {
            self.cancel_exchange_questions(&active.record().id)?;
            active
                .record_mut()
                .finish_open_turns(outcome, self.clock.now_ms())?;
            let (_, events) = self.cancel_pending_work(None)?;
            input.events.extend(events);
        }
        if outcome == ExchangeOutcome::Cancelled {
            if running.turn.pausing() {
                return Ok(Some(NextStep::Restart));
            }
            self.cancel_exchange_questions(&active.record().id)?;
        } else {
            let open = if outcome == ExchangeOutcome::Complete
                && self.view.questions.has_required_exchange_work(
                    &active.record().id,
                    running.turn.question_replies(),
                )? {
                // A detached answer can arrive before the turn releases its required question.
                active.record_mut().set_awaiting_input(true);
                Some(self.pause_for_next_turn(active)?)
            } else if active.record().awaiting_input() {
                Some(self.update_shared_exchange(active.shared_mut())?)
            } else if active.record().state() == ExchangeState::Running
                && outcome == ExchangeOutcome::Complete
                && !running.turn.stopping()
                && self
                    .view
                    .check_runner
                    .has_pending_checks(&active.record().id)?
            {
                finished.waiting_for_checks = true;
                Some(self.pause_for_next_turn(active)?)
            } else {
                None
            };
            if let Some(patch) = open {
                input.events.extend(patch.into_update());
                return Ok(Some(NextStep::Wait));
            }
            if matches!(
                outcome,
                ExchangeOutcome::Complete | ExchangeOutcome::Unknown
            ) && !running.turn.stopping()
                && active.record().has_running_background_terminals()
            {
                return Ok(None);
            }
        }
        self.begin_close(active, outcome)?;
        Ok(Some(NextStep::Close))
    }

    fn begin_close(&mut self, active: &mut ActiveExchange, outcome: ExchangeOutcome) -> Result<()> {
        let blocked = active.tools_blocked();
        let exchange = active.record_mut();
        // A cancelled follow-up can change the outcome after the close already began.
        if exchange.state() != ExchangeState::Finalizing
            || !matches!(
                outcome,
                ExchangeOutcome::Cancelled | ExchangeOutcome::Interrupted
            )
        {
            exchange.begin_finalization(outcome, self.clock.now_ms())?;
        }
        if outcome == ExchangeOutcome::Cancelled && blocked {
            active.close_tool_gate();
            active.checkpoint.take();
            active.record_mut().finalization_error = None;
        }
        Ok(())
    }

    /// Keep the original checkpoint and exchange open for the new configuration.
    fn pause_for_restarted_turn(&mut self, finishing: &mut Finishing<'_>) -> Result<()> {
        let now_ms = self.clock.now_ms();
        let exchange = finishing.active.record_mut();
        exchange.pause_for_restart(now_ms)?;
        self.store.save_restart_pause(exchange, now_ms)?;
        if let Some(replaced) = exchange.turn.len().checked_sub(1) {
            exchange.retire_responses_through(replaced);
            let patch = self.update_shared_exchange(finishing.active.shared_mut())?;
            finishing.input.events.extend(patch.into_update());
        }
        self.save_turn_metadata()
    }

    fn prepare_closing_checkpoint(
        &mut self,
        finishing: &mut Finishing<'_>,
    ) -> Result<Option<checkpoint_settlement::FinalCheckpointJob>> {
        let exchange = finishing.active.record();
        if self.checkpoint.is_none()
            || finishing.finished.closing_checkpoint.is_some()
            || exchange.state() != ExchangeState::Finalizing
            || exchange.finalization_error.is_some()
        {
            return Ok(None);
        }
        let outcome = exchange
            .finalization_outcome()
            .context("closing exchange has no outcome")?;
        self.prepare_final_checkpoint(exchange, outcome).map(Some)
    }

    fn keep_closing_checkpoint(
        &mut self,
        finishing: &mut Finishing<'_>,
        checkpoint: Result<checkpoint_settlement::FinalCheckpointResult>,
    ) -> Result<()> {
        let exchange = finishing.active.record_mut();
        match checkpoint {
            Ok(checkpoint) => {
                finishing.finished.closing_checkpoint =
                    self.stage_final_checkpoint(exchange, checkpoint)?;
            }
            Err(error) => {
                exchange.finalization_error = Some(crate::error::display_error_chain(&error));
            }
        }
        Ok(())
    }

    /// Restore the answer wait changed by a question while the turn was waiting.
    fn restore_question_state(&self, exchange: &mut Exchange) -> Result<()> {
        let timeline = SessionTimeline::lock(&self.view.timeline)?;
        if let Some(current) = timeline.exchange(&exchange.id) {
            exchange.set_awaiting_input(current.awaiting_input());
        }
        Ok(())
    }
}

impl Finishing<'_> {
    /// Decide how the exchange ends from the provider's result and any Stop.
    fn outcome(&self) -> ExchangeOutcome {
        use forge_exchange::turn::{TurnOutcome, TurnState};
        let exchange = self.active.record();
        // A cancel can arrive after the last turn completes but before the exchange closes.
        if self.running.turn.cancelling() {
            return ExchangeOutcome::Cancelled;
        }
        match &self.finished.outcome {
            Ok(_)
                if exchange.turn.last().is_some_and(|turn| {
                    matches!(
                        turn.state(),
                        TurnState::Finished {
                            outcome: TurnOutcome::Unknown
                        }
                    )
                }) =>
            {
                ExchangeOutcome::Unknown
            }
            Ok(_) if exchange.requires_user_input() => ExchangeOutcome::Interrupted,
            Ok(_) => ExchangeOutcome::Complete,
            Err(ProviderError::Cancelled) => ExchangeOutcome::Cancelled,
            Err(ProviderError::Interrupted) => ExchangeOutcome::Interrupted,
            Err(_) => ExchangeOutcome::Failed,
        }
    }
}

fn turn_report(
    session: &Session,
    finished: &FinishedTurn,
    running: &RunningTurn,
) -> Result<TurnReport> {
    match &finished.outcome {
        Ok(report) => Ok(report.clone()),
        Err(ProviderError::Cancelled | ProviderError::Interrupted) => {
            let native = crate::session::provider::TurnMetadata {
                provider_session_id: session
                    .info
                    .provider_session_id
                    .clone()
                    .map(TryInto::try_into)
                    .transpose()?
                    .or_else(|| running.turn.prompt().provider_session_id.clone()),
                capability: session.capability.clone(),
                ..Default::default()
            };
            Ok(running.turn.settlement().interrupted_report(TurnReport {
                native,
                ..Default::default()
            })?)
        }
        Err(error) => Err(crate::HarnessError::from(error.clone())
            .context("provider failed before the session could apply the turn")),
    }
}

/// Save the turn's metadata and refuse any tool change the report did not list.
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
