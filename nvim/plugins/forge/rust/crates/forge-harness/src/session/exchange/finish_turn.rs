//! Finish a provider turn: record its report, then continue, wait or close the exchange.

mod close;
mod goal;
mod plan;
mod reply;

use super::*;
use crate::session::ExchangeOutcome;
use crate::session::provider::threads::{SettlementCell, SettlementError, TurnMutationId};
use crate::session::provider::threads::{NativeReady, SettlementCheckout};
use forge_exchange::change::PinnedDiffRevisions;

/// The provider's result while the session applies it.
pub(crate) struct FinishedTurn {
    outcome: Result<TurnReport, ProviderError>,
    staged: Option<Box<turn_report::PendingTurnActions>>,
    goal_request_rejected: bool,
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
            closing_checkpoint: None,
            input_finished: false,
        })
    }

    /// Replace the result and discard everything derived from the previous one.
    fn replace_outcome(&mut self, outcome: Result<TurnReport, ProviderError>) {
        self.outcome = outcome;
        self.staged = None;
        self.goal_request_rejected = false;
        self.closing_checkpoint = None;
    }
}

/// Resume the turn after work that must run outside the session lock.
pub(in crate::session) enum FinishStep {
    Report,
    Refreshed(SettlementCheckout, NativeReady),
    Answer,
    Goal(task_progress::GoalProgressResult),
    Sources(crate::task::TaskPermit, std::collections::HashMap<String, String>),
    Seal,
    ProgressPublished,
    Terminals,
    Baseline(NextStep, Result<checkpoints::CheckpointRecord>),
    Links(NextStep, PendingUpdates, Option<PinnedDiffRevisions>),
    ReplyPublished(NextStep, Option<PinnedDiffRevisions>),
    Checkpoint(Result<checkpoint_settlement::FinalCheckpointResult>),
    Acknowledged(NextStep, Result<(), SettlementError>),
}

impl FinishStep {
    fn collect(job: impl Future<Output = Result<Self>> + Send + 'static) -> ExchangeAction {
        ExchangeAction::Run(ExchangeJob::Finish(Box::pin(job)))
    }

    pub(super) fn publish(self, updates: PendingUpdates) -> ExchangeAction {
        ExchangeAction::publish(updates, ExchangeStep::Finish(self))
    }
}

/// Choose whether the recorded turn needs an answer, a restart or a final checkpoint.
pub(in crate::session) enum NextStep {
    Wait,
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
    deferred: &'a mut Option<Box<ExchangeStep>>,
}

impl Finishing<'_> {
    fn wait_for(&mut self, step: FinishStep) -> ExchangeAction {
        *self.deferred = Some(Box::new(ExchangeStep::Finish(step)));
        ExchangeAction::Wait
    }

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

/// Retrieve a newer result without taking the turn's settlement ticket away from cleanup.
pub(super) fn refresh_report(turn: &Turn) -> Result<ExchangeAction> {
    let checkout = turn.settlement().checkout()?;
    if turn.has_retry() {
        checkout.ticket().context("prompt retry has no settlement ticket")?.retire_for_refresh();
    }
    let thread = turn.thread().clone();
    let scope = turn.scope().clone();
    Ok(FinishStep::collect(async move {
        let ready = thread.wait_ready(scope).await?;
        Ok(FinishStep::Refreshed(checkout, ready))
    }))
}

/// Record a turn, publish its report, then continue the exchange or close it.
pub(super) fn finish_turn(
    session: &mut Session,
    request: &mut InputRequest,
    step: FinishStep,
) -> Result<ExchangeAction> {
    with_finishing(session, request, |session, finishing| apply_finish_step(session, finishing, step))
}

fn apply_finish_step(
    session: &mut Session,
    finishing: &mut Finishing<'_>,
    step: FinishStep,
) -> Result<ExchangeAction> {
    use FinishStep::*;
    match step {
        Report => record_report(session, finishing),
        Refreshed(mut checkout, ready) => {
            checkout.replace(ready.ticket);
            drop(checkout);
            finishing.running.turn.settlement().set_batches(ready.batches)?;
            finishing.finished.replace_outcome(ready.outcome);
            check_exchange_is_current(session, finishing.active.record())?;
            record_report(session, finishing)
        }
        Answer => {
            if !goal::goal_answer_arrived(session, finishing)? {
                return Ok(finishing.wait_for(Answer));
            }
            record_goal_progress(session, finishing)
        }
        Goal(progress) => {
            let updates = goal::commit_workspace_progress(session, finishing, progress)?;
            publish_progress(session, finishing, updates)
        }
        Sources(permit, sources) => {
            let updates = goal::record_implementation_turn(session, finishing, &permit, sources)?;
            publish_progress(session, finishing, updates)
        }
        Seal => seal_turn(session, finishing),
        ProgressPublished => continue_turn(session, finishing),
        Terminals => finish_exchange(session, finishing),
        Baseline(next, result) => {
            super::opening_checkpoint::save_active_checkpoint(session, finishing.active, result)?;
            publish_reply(session, finishing, next)
        }
        Links(next, updates, pinned) => Ok(ReplyPublished(next, pinned).publish(updates)),
        ReplyPublished(next, pinned) => {
            if let Some(pinned) = pinned {
                session.store.stage_diff_revisions(pinned);
            }
            collect_turn(session, finishing, next)
        }
        Checkpoint(result) => {
            keep_closing_checkpoint(session, finishing, result)?;
            collect_turn(session, finishing, NextStep::Close)
        }
        Acknowledged(next, result) => match result {
            Ok(()) => close::end_turn(session, finishing, next),
            Err(SettlementError::Stale) => refresh_report(&finishing.running.turn),
            Err(error) => Err(error.into()),
        },
    }
}

fn record_report(session: &mut Session, finishing: &mut Finishing<'_>) -> Result<ExchangeAction> {
    apply_report(session, finishing)?;
    record_goal_progress(session, finishing)
}

fn record_goal_progress(session: &mut Session, finishing: &mut Finishing<'_>) -> Result<ExchangeAction> {
    use goal::ReportStep;
    Ok(match goal::next_report_step(session, finishing)? {
        None => finishing.wait_for(FinishStep::Answer),
        Some(ReportStep::Seal) => seal_turn(session, finishing)?,
        Some(ReportStep::Send(updates)) => FinishStep::Seal.publish(updates),
        Some(ReportStep::CaptureGoal(job)) => FinishStep::collect(async move {
            Ok(FinishStep::Goal(job.run().await?))
        }),
        Some(ReportStep::CapturePlannedSources { job, permit }) => FinishStep::collect(async move {
            Ok(FinishStep::Sources(permit, job.run().await?))
        }),
    })
}

fn publish_progress(session: &mut Session, finishing: &mut Finishing<'_>, updates: Option<PendingUpdates>) -> Result<ExchangeAction> {
    match updates {
        Some(updates) => Ok(FinishStep::Seal.publish(updates)),
        None => seal_turn(session, finishing),
    }
}

fn seal_turn(session: &mut Session, finishing: &mut Finishing<'_>) -> Result<ExchangeAction> {
    goal::seal_report(session, finishing)?;
    Ok(FinishStep::ProgressPublished.publish(crate::session::pending_updates::pending_updates(session, Vec::new())?))
}

fn continue_turn(session: &mut Session, finishing: &mut Finishing<'_>) -> Result<ExchangeAction> {
    record_turn_progress(session, finishing)?;
    if finishing.running.turn.has_retry() {
        match resend_prompt(session, finishing)? {
            Resend::Sent => return Ok(ExchangeAction::Wait),
            Resend::Cancelled => return record_report(session, finishing),
            Resend::Finish => finishing.running.turn.discard_retry(),
        }
    }
    finish_exchange(session, finishing)
}

fn finish_exchange(session: &mut Session, finishing: &mut Finishing<'_>) -> Result<ExchangeAction> {
    let Some(next) = next_step(session, finishing)? else {
        return Ok(finishing.wait_for(FinishStep::Terminals));
    };
    if !matches!(next, NextStep::Wait) && let Some(baseline) = finishing.active.checkpoint.take() {
        return Ok(FinishStep::collect(async move {
            Ok(FinishStep::Baseline(next, baseline.finish().await))
        }));
    }
    publish_reply(session, finishing, next)
}

fn publish_reply(session: &mut Session, finishing: &mut Finishing<'_>, next: NextStep) -> Result<ExchangeAction> {
    if matches!(next, NextStep::Restart) {
        pause_for_restarted_turn(session, finishing)?;
    }
    let (updates, links) = reply::prepare_reply(session, finishing)?;
    let Some(links) = links else {
        return Ok(FinishStep::ReplyPublished(next, None).publish(updates));
    };
    Ok(FinishStep::collect(async move {
        let pinned = match links.resolve().await {
            Ok(pinned) => Some(pinned),
            Err(error) => {
                tracing::warn!(%error, "could not pin linked diff revisions");
                None
            }
        };
        Ok(FinishStep::Links(next, updates, pinned))
    }))
}

/// Capture again when late activity changed the exchange during the previous capture.
fn collect_turn(session: &mut Session, finishing: &mut Finishing<'_>, next: NextStep) -> Result<ExchangeAction> {
    if matches!(next, NextStep::Close) && let Some(capture) = prepare_closing_checkpoint(session, finishing)? {
        return Ok(FinishStep::collect(async move {
            Ok(FinishStep::Checkpoint(capture.run().await))
        }));
    }
    let acknowledgment = reply::prepare_acknowledgment(session, finishing)?;
    Ok(FinishStep::collect(async move {
        Ok(FinishStep::Acknowledged(next, acknowledgment.run().await))
    }))
}

fn with_finishing<T>(
    session: &mut Session,
    request: &mut InputRequest,
    change: impl FnOnce(&mut Session, &mut Finishing<'_>) -> Result<T>,
) -> Result<T> {
    let mut active = session
        .exchange
        .take()
        .context("the finished turn has no exchange")?;
    let result = (|| {
        let InputStage::Turn { running, finished } = &mut request.stage else {
            crate::error::bail!("the finished turn is missing");
        };
        let mut turn = finished.take().context("the turn has no result")?;
        let result = change(
            session,
            &mut Finishing {
                active: &mut active,
                running,
                input: &mut request.input,
                finished: &mut turn,
                deferred: &mut request.deferred,
            },
        );
        // Resending the prompt starts another turn, which has no result yet.
        if !running.turn.is_active() {
            *finished = Some(turn);
        }
        result
    })();
    session.exchange = Some(active);

    result
}

fn check_exchange_is_current(session: &Session, exchange: &Exchange) -> Result<()> {
    let latest = super::open_exchange::current_exchange(session)?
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
fn apply_report(session: &mut Session, finishing: &mut Finishing<'_>) -> Result<()> {
    let Finishing {
        active,
        running,
        input,
        finished,
        ..
    } = finishing;
    let mut output = turn_report(session, finished, running)?;
    if output.goal_request.is_some()
        && (finished.outcome.is_err()
            || !crate::session::tasks::latest_turn_completed_normally(active.record())
            || active.record().requires_user_input())
    {
        output.goal_request.take();
        finished.goal_request_rejected = true;
    }
    let mut staged = super::turn_report::apply_turn_result(session,
        active.record_mut(),
        output,
        running.turn.prompt().mode,
        running.plan.task.as_ref().map(|task| &task.permit),
        running.turn.settlement(),
    )?;
    if staged.output.goal_request.is_some()
        && session.question_model.is_some()
        && !session.view.questions.snapshot().required_pending()
        && let Some(discussion) = input.question_discussion.take()
    {
        super::start::question::finish_question_discussion(session, discussion)?;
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
fn record_turn_progress(session: &mut Session, finishing: &mut Finishing<'_>) -> Result<()> {
    finishing.running.turn.settlement().validate_mutations()?;
    if finishing.outcome() == ExchangeOutcome::Complete {
        plan::record_planning_progress(session, finishing)?;
    }
    let events = crate::session::agent_events::retire_agents(session, &finishing.active.record().id)?;
    finishing.input.events.extend(events);
    Ok(())
}

/// Send the prompt again unless Stop or the preceding result ends the turn.
fn resend_prompt(session: &mut Session, finishing: &mut Finishing<'_>) -> Result<Resend> {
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
    if finished.outcome.is_err() || session.view.check_runner.has_pending_checks(exchange_id)? {
        return Ok(Resend::Finish);
    }
    check_exchange_is_current(session, active.record())?;
    running.turn.resend()?;
    running.questions.enabled = true;
    Ok(Resend::Sent)
}

/// Keep the exchange open while it still owes an answer, a check result or a restart.
///
/// Return `None` while a background terminal from this turn is still running.
fn next_step(session: &mut Session, finishing: &mut Finishing<'_>) -> Result<Option<NextStep>> {
    let outcome = finishing.outcome();
    let Finishing {
        active,
        running,
        input,
        ..
    } = finishing;
    if outcome == ExchangeOutcome::Interrupted && session.provider_runtime.provider.session_lost()
    {
        crate::session::stop::cancel_exchange_questions(session, &active.record().id)?;
        active
            .record_mut()
            .finish_open_turns(outcome, session.clock.now_ms())?;
        let (_, events) = crate::session::stop::cancel_pending_work(session, None)?;
        input.events.extend(events);
    }
    if outcome == ExchangeOutcome::Cancelled {
        if running.turn.pausing() {
            return Ok(Some(NextStep::Restart));
        }
        crate::session::stop::cancel_exchange_questions(session, &active.record().id)?;
    } else {
        let open = if outcome == ExchangeOutcome::Complete
            && session.view.questions.has_required_exchange_work(
                &active.record().id,
                running.turn.question_replies(),
            )? {
            // A detached answer can arrive before the turn releases its required question.
            active.record_mut().set_awaiting_input(true);
            Some(super::timeline_updates::pause_for_next_turn(session, active)?)
        } else if active.record().awaiting_input() {
            Some(super::timeline_updates::update_shared_exchange(session, active.shared_mut())?)
        } else if active.record().state() == ExchangeState::Running
            && outcome == ExchangeOutcome::Complete
            && !running.turn.stopping()
            && session
                .view
                .check_runner
                .has_pending_checks(&active.record().id)?
        {
            Some(super::timeline_updates::pause_for_next_turn(session, active)?)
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
    begin_close(session, active, outcome)?;
    Ok(Some(NextStep::Close))
}

fn begin_close(session: &mut Session, active: &mut ActiveExchange, outcome: ExchangeOutcome) -> Result<()> {
    let blocked = active.tools_blocked();
    let exchange = active.record_mut();
    // A cancelled follow-up can change the outcome after the close already began.
    if exchange.state() != ExchangeState::Finalizing
        || !matches!(
            outcome,
            ExchangeOutcome::Cancelled | ExchangeOutcome::Interrupted
        )
    {
        exchange.begin_finalization(outcome, session.clock.now_ms())?;
    }
    if outcome == ExchangeOutcome::Cancelled && blocked {
        active.close_tool_gate();
        active.checkpoint.take();
        active.record_mut().finalization_error = None;
    }
    Ok(())
}

/// Keep the original checkpoint and exchange open for the new configuration.
fn pause_for_restarted_turn(session: &mut Session, finishing: &mut Finishing<'_>) -> Result<()> {
    let now_ms = session.clock.now_ms();
    let exchange = finishing.active.record_mut();
    exchange.pause_for_restart(now_ms)?;
    crate::history::exchange::writes::save_restart_pause(&mut session.store, exchange, now_ms)?;
    if let Some(replaced) = exchange.turn.len().checked_sub(1) {
        exchange.retire_responses_through(replaced);
        let patch = super::timeline_updates::update_shared_exchange(session, finishing.active.shared_mut())?;
        finishing.input.events.extend(patch.into_update());
    }
    session.save_turn_metadata()
}

fn prepare_closing_checkpoint(
    session: &mut Session,
    finishing: &mut Finishing<'_>,
) -> Result<Option<checkpoint_settlement::FinalCheckpointJob>> {
    let exchange = finishing.active.record();
    if session.checkpoint.is_none()
        || finishing.finished.closing_checkpoint.is_some()
        || exchange.state() != ExchangeState::Finalizing
        || exchange.finalization_error.is_some()
    {
        return Ok(None);
    }
    let outcome = exchange
        .finalization_outcome()
        .context("closing exchange has no outcome")?;
    crate::session::checkpoint_settlement::prepare_final_checkpoint(session, exchange, outcome).map(Some)
}

fn keep_closing_checkpoint(
    session: &mut Session,
    finishing: &mut Finishing<'_>,
    checkpoint: Result<checkpoint_settlement::FinalCheckpointResult>,
) -> Result<()> {
    let exchange = finishing.active.record_mut();
    match checkpoint {
        Ok(checkpoint) => {
            finishing.finished.closing_checkpoint =
                crate::session::checkpoint_settlement::current_checkpoint(session, exchange, checkpoint)?;
        }
        Err(error) => {
            exchange.finalization_error = Some(crate::error::display_error_chain(&error));
        }
    }
    Ok(())
}

/// Restore the answer wait changed by a question while the turn was waiting.
fn restore_question_state(session: &Session, exchange: &mut Exchange) -> Result<()> {
    let timeline = SessionTimeline::lock(&session.view.timeline)?;
    if let Some(current) = timeline.exchange(&exchange.id) {
        exchange.set_awaiting_input(current.awaiting_input());
    }
    Ok(())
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
