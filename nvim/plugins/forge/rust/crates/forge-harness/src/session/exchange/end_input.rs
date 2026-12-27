//! End a failed or cancelled input: stop its provider work, close the exchange, report why.

use super::opening_checkpoint::AbortedCheckpoint;
use crate::session::checkpoints::CheckpointRecord;

use tokio::task::JoinSet;

use super::*;
use crate::session::ExchangeOutcome;
use crate::session::checkpoint_settlement::{FinalCheckpointJob, FinalCheckpointResult};
use crate::session::recovery::{BlockReason, RecoveryAction};
use crate::session::provider::threads::ThreadHandle;
use crate::session::services::StopResources;
use crate::session::turn_interrupt::TurnInterrupt;
use start::{ExchangeDraft, PreparedPrompt};

/// Preserve the first failure and any distinct cleanup or presentation failure.
pub(crate) struct InputEnd {
    action: RecoveryAction,
    original: crate::HarnessError,
    cleanup: Option<ProviderError>,
    pub(super) secondary: Vec<crate::HarnessError>,
    /// The exchange has no usable opening checkpoint to compare against.
    opening_checkpoint_missing: bool,
}

impl InputEnd {
    fn outcome(&self) -> ExchangeOutcome {
        if self.cancelled() {
            ExchangeOutcome::Cancelled
        } else {
            ExchangeOutcome::Failed
        }
    }

    fn cancelled(&self) -> bool {
        matches!(
            self.original.kind(),
            crate::HarnessError::TurnCancelledError(_)
        )
    }

    fn record<T>(&mut self, result: Result<T>, during: &'static str) -> Option<T> {
        result
            .map_err(|error| self.secondary.push(error.context(during)))
            .ok()
    }

    /// Explain why the exchange failed. A stop that worked needs no explanation.
    fn reason(&self) -> Option<String> {
        if self.cancelled() && self.cleanup.is_none() {
            return None;
        }
        let mut diagnostic = format!("{:#}", self.original);
        if let Some(cleanup) = &self.cleanup {
            diagnostic.push_str(&format!("\nnative cleanup failed: {cleanup}"));
        }
        Some(diagnostic)
    }

    fn into_error(self) -> (crate::HarnessError, RecoveryAction) {
        let action = self.action.settled(self.cleanup.as_ref(), &self.secondary);
        if self.cleanup.is_none() && self.secondary.is_empty() {
            return (self.original, action);
        }
        let original_message = format!("{:#}", self.original);
        let error = self
            .original
            .context(crate::HarnessError::TurnExecutionError {
                original_message,
                cleanup: self.cleanup.map(Box::new),
                secondary: self.secondary,
            });
        (error, action)
    }
}

/// Provider work to end before the exchange can close.
enum ProviderWork {
    Turn {
        interrupt: Box<TurnInterrupt>,
        user_stop: Arc<TurnCancellationSignal>,
    },
    /// The failure left the turn's thread unusable.
    Thread(Arc<ThreadHandle>),
    /// The turn never started, but its thread could have opened.
    Opening {
        registry: Arc<crate::session::provider::ProviderRuntime>,
        session_id: crate::session::provider::SessionId,
    },
    /// The provider is already idle.
    Nothing,
}

/// Resume cleanup with the evidence collected since the last session decision.
pub(in crate::session) enum EndStep {
    Collect {
        sends: JoinSet<Result<ProviderAttempt>>,
        resources: Option<StopResources>,
    },
    ProviderEnded(Result<(), ProviderError>),
    OpeningCaptured(Result<CheckpointRecord>),
    OpeningAborted(Result<()>),
    Checkpoint(Result<FinalCheckpointResult>),
    EarlierPublished(Option<PendingUpdates>),
    ReportPublished,
    Drained,
    Acknowledged(Result<()>),
    Failed(crate::HarnessError),
}

impl EndStep {
    fn collect(job: impl Future<Output = Self> + Send + 'static) -> ExchangeAction {
        ExchangeAction::Run(ExchangeJob::Collect(Box::pin(job)))
    }

    fn publish(self, updates: PendingUpdates) -> ExchangeAction {
        ExchangeAction::publish(updates, ExchangeStep::End(self))
    }
}

/// Stop the provider, save the exchange, then report the failure before acknowledgment.
pub(super) fn continue_input_end(
    session: &mut Session,
    request: &mut InputRequest,
    step: EndStep,
) -> Result<ExchangeAction> {
    match advance_input_end(session, request, step) {
        Ok(Some(action)) => return Ok(action),
        Ok(None) => {}
        Err(error) => request.ending()?.reason.secondary.push(error.context("close failed input")),
    }
    reply_to_ended_input(session, request)
}

fn advance_input_end(
    session: &mut Session,
    request: &mut InputRequest,
    step: EndStep,
) -> Result<Option<ExchangeAction>> {
    use EndStep::*;
    let ending = &mut request.ending()?;
    let action = match step {
        Collect { sends, resources } => {
            let Some(work) = provider_work_to_end(session, ending, resources.as_ref())? else {
                request.deferred = Some(Box::new(ExchangeStep::End(Collect { sends, resources })));
                return Ok(Some(ExchangeAction::Wait));
            };
            EndStep::collect(async move { ProviderEnded(work.end(sends).await) })
        }
        ProviderEnded(result) => {
            record_provider_end(session, ending, result)?;
            resolve_opening_checkpoint(session, ending)?
        }
        OpeningCaptured(checkpoint) => {
            save_opening_on_exit(session, ending, checkpoint)?;
            close_on_exit(session, ending)?
        }
        OpeningAborted(result) => {
            ending.reason.record(result, "collect failed opening checkpoint");
            close_on_exit(session, ending)?
        }
        Checkpoint(result) => {
            save_input_close(session, ending, result)?;
            report_input_end(session, ending)?
        }
        EarlierPublished(updates) => publish_input_end(updates),
        ReportPublished => ExchangeAction::AfterJobs(Box::new(ExchangeStep::End(Drained))),
        Drained => {
            let Some(acknowledgment) = prepare_stop_acknowledgment(ending)? else {
                return Ok(None);
            };
            EndStep::collect(async move { Acknowledged(acknowledgment.run().await.map_err(Into::into)) })
        }
        Acknowledged(result) => {
            ending.reason.record(result, "acknowledge stopped turn");
            return Ok(None);
        }
        Failed(error) => return Err(error),
    };
    Ok(Some(action))
}

/// Close at once when tools were still waiting for the checkpoint. Otherwise keep it.
fn resolve_opening_checkpoint(
    session: &mut Session,
    ending: &mut EndingInput<'_>,
) -> Result<ExchangeAction> {
    let opening = ending.running.is_none();
    let failed = ending.exchange_id();
    let Some(active) = session
        .exchange
        .as_mut()
        .filter(|active| failed.as_ref() == Some(&active.exchange_id))
    else {
        return close_on_exit(session, ending);
    };
    let capture = active.checkpoint.take();

    let cancelled = ending.reason.cancelled();
    if !active.tools_blocked() || (capture.is_none() && (opening || !cancelled)) {
        return match capture {
            Some(task) => Ok(EndStep::collect(async move {
                EndStep::OpeningCaptured(task.finish().await)
            })),
            None => close_on_exit(session, ending),
        };
    }
    active.close_tool_gate();
    let aborted = capture.map(|task| AbortedCheckpoint::new(task, session.provider_threads()));
    // Join the checkpoint worker even if saving the failed exchange also fails.
    let closed = with_input_exchange(session, ending, |session, exchange, ending| {
        crate::session::stop::cancel_exchange_questions(session, &exchange.id)?;
        let failure = &*ending.reason;
        let closing = Arc::make_mut(exchange);
        closing.set_awaiting_input(false);
        closing.finalization_error = failure.reason();
        save_input_exchange(session, exchange, ending, None)
    });
    ending
        .reason
        .record(closed, "close exchange before its tools started");
    match aborted {
        Some(task) => Ok(EndStep::collect(async move {
            EndStep::OpeningAborted(task.collect().await)
        })),
        None => close_on_exit(session, ending),
    }
}

fn save_opening_on_exit(
    session: &mut Session,
    ending: &mut EndingInput<'_>,
    checkpoint: Result<CheckpointRecord>,
) -> Result<()> {
    let saved = if ending.running.is_none() {
        super::open_exchange::update_waiting_exchange(session, |session, active| {
            super::opening_checkpoint::save_active_checkpoint(session, active, checkpoint)
        })
    } else {
        let mut active = session
            .exchange
            .take()
            .context("the failed turn has no exchange")?;
        let saved = super::opening_checkpoint::save_active_checkpoint(session, &mut active, checkpoint);
        session.exchange = Some(active);
        saved
    };
    // Without its opening checkpoint, a prompt that never ran has nothing to compare.
    ending.reason.opening_checkpoint_missing = saved.is_err() && ending.running.is_none();
    ending
        .reason
        .record(saved, "initial checkpoint failed during cleanup");
    Ok(())
}

fn close_on_exit(session: &mut Session, ending: &mut EndingInput<'_>) -> Result<ExchangeAction> {
    if let Some(capture) = begin_input_close(session, ending)? {
        return Ok(EndStep::collect(async move { EndStep::Checkpoint(capture.run().await) }));
    }
    report_input_end(session, ending)
}

fn report_input_end(session: &mut Session, ending: &mut EndingInput<'_>) -> Result<ExchangeAction> {
    let (events, updates) = prepare_end_report(session, ending)?;
    if events.is_empty() {
        return Ok(publish_input_end(updates));
    }
    Ok(EndStep::EarlierPublished(updates).publish(PendingUpdates::from_events(events)))
}

fn publish_input_end(updates: Option<PendingUpdates>) -> ExchangeAction {
    match updates {
        Some(updates) => EndStep::ReportPublished.publish(updates),
        None => ExchangeAction::AfterJobs(Box::new(ExchangeStep::End(EndStep::Drained))),
    }
}

impl ProviderWork {
    /// Wait for the provider, then for the sends it was still answering.
    async fn end(self, mut sends: JoinSet<Result<ProviderAttempt>>) -> Result<(), ProviderError> {
        let ended = match self {
            Self::Nothing => Ok(()),
            Self::Turn {
                interrupt,
                user_stop,
            } => interrupt.run_until_stopped(&user_stop).await,
            Self::Thread(thread) => thread.close().await,
            Self::Opening {
                registry,
                session_id,
            } => registry.fence(&session_id).await,
        };
        if ended.is_err() {
            // The provider might never answer these sends.
            sends.shutdown().await;
            return ended;
        }
        while let Some(result) = sends.join_next().await {
            if let Err(error) = result {
                return Err(crate::session::provider::lifecycle_error::classify_source(
                    forge_provider_api::ProviderOperation::ThreadClose,
                    &error,
                ));
            }
        }
        Ok(())
    }
}

/// The state a failure step reads and changes.
pub(super) struct EndingInput<'a> {
    pub(super) reason: &'a mut InputEnd,
    pub(super) input: &'a mut Input,
    /// Present when the input failed before its turn started.
    pub(super) draft: Option<&'a mut ExchangeDraft>,
    pub(super) running: Option<&'a mut RunningTurn>,
}

impl EndingInput<'_> {
    /// Get the exchange the input opened, if it got that far.
    fn exchange_id(&self) -> Option<forge_provider_api::ExchangeId> {
        match &self.running {
            Some(running) => Some(running.turn.scope().exchange_id.clone()),
            None => Some(
                self.draft
                    .as_ref()?
                    .prepared_prompt
                    .as_ref()?
                    .exchange_id
                    .clone(),
            ),
        }
    }

    fn take_prepared(&mut self) -> Option<PreparedPrompt> {
        self.draft.as_mut()?.prepared_prompt.take()
    }
}

/// Change the failed exchange, whether or not its provider turn started.
///
/// Return `None` when the input failed before it had an exchange.
fn with_input_exchange<T>(
    session: &mut Session,
    ending: &mut EndingInput<'_>,
    change: impl FnOnce(&mut Session, &mut Arc<Exchange>, &mut EndingInput<'_>) -> Result<T>,
) -> Result<Option<T>> {
    if ending.running.is_some() {
        let mut active = session
            .exchange
            .take()
            .context("the failed turn has no exchange")?;
        let result = change(session, active.shared_mut(), ending);
        session.exchange = Some(active);
        return result.map(Some);
    }
    let Some(id) = ending.exchange_id() else {
        return Ok(None);
    };
    // An earlier exchange can still be closing, so this one may live only in the timeline.
    let Some(mut exchange) = super::open_exchange::timeline_exchange(session, id.as_str())? else {
        return Ok(None);
    };
    let result = change(session, &mut exchange, ending);
    super::timeline_updates::retain_exchange(session, &mut ActiveExchange::new(exchange))?;
    result.map(Some)
}

/// Fail the input with the action its error calls for.
pub(in crate::session) fn end_input(
    request: &mut InputRequest,
    error: crate::HarnessError,
) -> Result<ExchangeAction> {
    let action = match request.running() {
        Some(_) => RecoveryAction::input_error(&error),
        None => RecoveryAction::turn_start(&error),
    };
    end_input_with(request, error, action)
}

/// Stop accepting work for the input and start its cleanup once.
pub(super) fn end_input_with(
    request: &mut InputRequest,
    error: crate::HarnessError,
    mut action: RecoveryAction,
) -> Result<ExchangeAction> {
    if let Some(failure) = &mut request.reason {
        // A refused change reports only that this failure already ended the input.
        if !matches!(error.kind(), crate::HarnessError::TurnCancelledError(_)) {
            failure
                .secondary
                .push(error.context("additional request failure"));
        }
        return Ok(ExchangeAction::Wait);
    }
    request.reject_callbacks();
    // Cancellation revokes the old task's permit before its last results drain.
    let clean = matches!(error.kind(), crate::HarnessError::ProviderError(error)
        if error.is_clean_cancellation());
    let cancelling = match request.running() {
        Some(running) => running.turn.cancelling(),
        None => request.stop_requested(),
    };
    let stale = request.running().is_some()
        && matches!(error.kind(), crate::HarnessError::StaleTaskError(_));
    let original = if cancelling && (clean || stale) {
        action = RecoveryAction::Interrupt;
        TurnCancelledError.into()
    } else {
        error
    };
    request.deferred = None;
    request.reason = Some(InputEnd {
        action,
        original,
        cleanup: None,
        secondary: Vec::new(),
        opening_checkpoint_missing: false,
    });
    let mut sends = JoinSet::new();
    if let InputStage::Turn { running, finished } = &mut request.stage {
        *finished = None;
        sends = running.turn.begin_drain();
    }
    Ok(ExchangeAction::CollectInput { sends, opening: request.running().is_none() })
}

/// Choose what to end once any Stop that ended an opening has reported its result.
fn provider_work_to_end(
    session: &mut Session,
    ending: &mut EndingInput<'_>,
    resources: Option<&StopResources>,
) -> Result<Option<ProviderWork>> {
    let action = ending.reason.action;
    if let Some(running) = &ending.running {
        let turn = &running.turn;
        return Ok(Some(match action {
            RecoveryAction::Keep => ProviderWork::Nothing,
            RecoveryAction::Interrupt | RecoveryAction::Block(_) => ProviderWork::Turn {
                interrupt: Box::new(TurnInterrupt::new(
                    turn.thread().clone(),
                    turn.scope().clone(),
                    None,
                    session.provider_handle(),
                    resources.cloned(),
                )),
                user_stop: turn.user_stop().clone(),
            },
            RecoveryAction::ReplaceSession => ProviderWork::Thread(turn.thread().clone()),
        }));
    }
    let Some(draft) = ending.draft.as_deref_mut() else {
        return Ok(Some(ProviderWork::Nothing));
    };
    let stop = draft.stop.as_ref().map(|stop| stop.status);
    if stop == Some(StopStatus::Pending) {
        return Ok(None);
    }
    if let Some(mut earlier) = draft.closing_exchange.take() {
        let recorded = super::pending_close::record_close_error(session, &mut earlier, &ending.reason.original);
        ending
            .reason
            .record(recorded, "record an earlier exchange close failure");
    }
    let Some(prepared) = &draft.prepared_prompt else {
        return Ok(Some(ProviderWork::Nothing));
    };
    let rejected = prepared
        .submission
        .failed(format!("{:#}", ending.reason.original));
    ending.reason.record(rejected, "record rejected input");
    if ending.reason.cancelled() {
        let cancelled = prepared
            .submission
            .retire(None)
            .map(drop)
            .map_err(crate::HarnessError::from);
        ending
            .reason
            .record(cancelled, "cancel unsubmitted input");
    }
    if stop == Some(StopStatus::Confirmed) || action == RecoveryAction::Keep {
        return Ok(Some(ProviderWork::Nothing));
    }
    Ok(Some(ProviderWork::Opening {
        registry: session.provider_threads(),
        session_id: crate::session::provider::SessionId::from(session.info.id.as_str()),
    }))
}

fn record_provider_end(
    session: &mut Session,
    ending: &mut EndingInput<'_>,
    ended: Result<(), ProviderError>,
) -> Result<()> {
    ending.reason.cleanup = ended.err();
    if ending.running.is_some() {
        with_input_exchange(session, ending, |session, exchange, ending| {
            let events = crate::session::agent_events::retire_agents(session, &exchange.id)?;
            ending.input.events.extend(events);
            Ok(())
        })?;
    }
    Ok(())
}

/// Finish the exchange's turns, then capture its workspace or close without a capture.
fn begin_input_close(
    session: &mut Session,
    ending: &mut EndingInput<'_>,
) -> Result<Option<FinalCheckpointJob>> {
    let capture = with_input_exchange(session, ending, |session, exchange, ending| {
        if exchange.is_finished() {
            return Ok(None);
        }
        let closing = close_input_exchange(session, exchange, ending);
        if let Err(error) = &closing {
            append_diagnostic(
                Arc::make_mut(exchange),
                crate::error::display_error_chain(error),
            );
        }
        Ok(ending
            .reason
            .record(closing, "finalize failed exchange")
            .flatten())
    })?;
    Ok(capture.flatten())
}

fn close_input_exchange(
    session: &mut Session,
    exchange: &mut Arc<Exchange>,
    ending: &mut EndingInput<'_>,
) -> Result<Option<FinalCheckpointJob>> {
    let failure = &*ending.reason;
    let outcome = failure.outcome();
    let now_ms = session.clock.now_ms();
    let closing = Arc::make_mut(exchange);
    closing.begin_finalization(outcome, now_ms)?;
    if failure.opening_checkpoint_missing {
        closing.finalization_error = Some(match failure.secondary.last() {
            Some(error) => format!("{error:#}"),
            None => "opening checkpoint unavailable".to_owned(),
        });
    } else if let Some(reason) = failure.reason() {
        closing.finalization_error = Some(reason);
    }
    closing.finish_open_turns(outcome, now_ms)?;
    if session.checkpoint.is_none() || failure.opening_checkpoint_missing {
        save_input_exchange(session, exchange, ending, None)?;
        return Ok(None);
    }
    crate::session::checkpoint_settlement::prepare_final_checkpoint(session, closing, outcome).map(Some)
}

/// Save and show the closed exchange together, so no reader sees a saved failure still running.
fn save_input_exchange(
    session: &mut Session,
    exchange: &mut Arc<Exchange>,
    ending: &mut EndingInput<'_>,
    checkpoint: Option<Result<FinalCheckpointResult>>,
) -> Result<()> {
    let outcome = ending.reason.outcome();
    crate::session::checkpoint_settlement::save_close(session, Arc::make_mut(exchange), outcome, checkpoint, None)?;
    match super::timeline_updates::update_shared_exchange(session, exchange) {
        Ok(patch) => ending.input.events.extend(patch.into_update()),
        Err(error) => tracing::warn!(%error, "could not present failed exchange"),
    }
    Ok(())
}

fn save_input_close(
    session: &mut Session,
    ending: &mut EndingInput<'_>,
    checkpoint: Result<FinalCheckpointResult>,
) -> Result<()> {
    with_input_exchange(session, ending, |session, exchange, ending| {
        let saved = save_input_exchange(session, exchange, ending, Some(checkpoint));
        ending.reason.record(saved, "close failed exchange");
        Ok(())
    })
    .map(drop)
}

/// Show the closed exchange and, unless the user cancelled it, the error.
fn prepare_end_report(
    session: &mut Session,
    ending: &mut EndingInput<'_>,
) -> Result<(Vec<EditorUpdate>, Option<PendingUpdates>)> {
    let mut updates = Vec::new();
    match show_input_exchange(session, ending) {
        Ok(patch) => updates.extend(patch.map(SessionUpdate::DocumentChanged)),
        Err(error) => tracing::warn!(%error, "could not present failed exchange"),
    }
    if let Some(discussion) = ending.input.question_discussion.take() {
        let finished = super::start::question::finish_question_discussion(session, discussion);
        ending.reason.record(finished, "restore question state");
    }
    // The transcript's cancelled heading reports a requested stop or reconfiguration.
    if !ending.reason.cancelled() {
        updates.push(failure_diagnostic(session, &ending.reason.original));
    }
    let updates = crate::session::pending_updates::pending_updates(session, updates);
    let updates = ending
        .reason
        .record(updates, "collect editor updates after failure");
    Ok((std::mem::take(&mut ending.input.events), updates))
}

fn show_input_exchange(
    session: &mut Session,
    ending: &mut EndingInput<'_>,
) -> Result<Option<TimelineChange>> {
    let shown = with_input_exchange(session, ending, |session, exchange, ending| {
        if ending.running.is_none() {
            super::open_exchange::release_exchange(session, &exchange.id);
        }
        let mut shown = super::open_exchange::timeline_exchange(session, &exchange.id)?
            .filter(|shown| shown.is_finished() && !exchange.is_finished())
            .unwrap_or_else(|| Arc::clone(exchange));
        super::timeline_updates::update_shared_exchange(session, &mut shown)
    });
    ending.take_prepared();
    shown
}

fn failure_diagnostic(session: &Session, error: &crate::HarnessError) -> SessionUpdate {
    SessionUpdate::Diagnostic {
        diagnostic: updates::DiagnosticView {
            kind: forge_provider_api::ProviderErrorKind::Unknown,
            message: forge_provider_api::SanitizedMessage::new(error.display_message())
                .expect("host diagnostic is nonempty"),
            severity: updates::DiagnosticSeverity::Error,
            scope: crate::session::provider::EventScope::Binding {
                thread_id: forge_provider_api::ThreadId::from(
                    crate::session::provider::ThreadIdentity::root(&session.info.id),
                ),
            },
        },
    }
}

/// Record the task's failure and leave the reply for the caller.
fn reply_to_ended_input(session: &mut Session, request: &mut InputRequest) -> Result<ExchangeAction> {
    let mut failure = request.reason.take().context("input end reason missing")?;
    let pausing = request
        .stop()
        .is_some_and(|stop| stop.reason == StopReason::Pause);
    if !pausing {
        let recorded = record_task_failure(session, request);
        failure.record(recorded, "record task failure");
    }
    if let Some(running) = request.running_mut() {
        // Release unsent steering so the queue can reclaim it before reconfiguration.
        running.turn.steering.discard_unsent();
        if let Err(error) = running.turn.finish_cancelled_tools() {
            if failure.action != RecoveryAction::Block(BlockReason::Storage) {
                failure.action = RecoveryAction::Block(BlockReason::Host);
            }
            failure
                .secondary
                .push(error.context("finish tool changes for a failed input"));
        }
    }
    // A confirmed stop ends the turn normally. Treating it as a provider failure
    // would prevent queued input from starting.
    if request
        .stop()
        .is_some_and(|stop| stop.status == StopStatus::Confirmed)
        && failure.cancelled()
        && failure.cleanup.is_none()
        && failure.secondary.is_empty()
    {
        let reason = failure.original.to_string();
        let cause = if pausing {
            PromptFailure::ReturnToQueue(reason)
        } else {
            PromptFailure::Cancelled(reason)
        };
        return Ok(ExchangeAction::Finish(Box::new(ExchangeResult {
            response: Err(cause),
            events: std::mem::take(&mut request.input.events),
        })));
    }
    let (error, action) = failure.into_error();
    Ok(ExchangeAction::Stopped(error, action))
}

fn record_task_failure(session: &mut Session, request: &InputRequest) -> Result<()> {
    use crate::session::input::InputKind;
    let permit = match (request.running(), &request.input.kind) {
        (Some(running), _) => running.plan.task.as_ref().map(|task| task.permit.clone()),
        (
            None,
            InputKind::TaskEntry { revision, .. } | InputKind::TaskFollowUp { revision, .. },
        ) => session
            .tasks
            .current()?
            .filter(|task| &task.revision == revision)
            .map(|task| task.permit()),
        _ => None,
    };
    if let Some(permit) = permit {
        let _ = session.tasks.record_exchange_failure(
            &mut session.store,
            &permit,
            session.clock.now_ms(),
        )?;
    }
    Ok(())
}

/// Acknowledge a turn the provider stopped cleanly. A closed thread owes nothing.
fn prepare_stop_acknowledgment(
    ending: &mut EndingInput<'_>,
) -> Result<Option<TurnAcknowledgment>> {
    let Some(running) = ending
        .running
        .as_ref()
        .filter(|_| ending.reason.cleanup.is_none()
            && matches!(ending.reason.action, RecoveryAction::Keep | RecoveryAction::Interrupt))
    else {
        return Ok(None);
    };
    let cell = running.turn.settlement().clone();
    let owed = (|| -> Result<bool> {
        if cell.checkout()?.ticket().is_none() {
            return Ok(false);
        }
        cell.seal_mutations(&[])?;
        Ok(true)
    })();
    let owed = ending
        .reason
        .record(owed, "read stopped turn for acknowledgment");
    Ok((owed == Some(true)).then(|| TurnAcknowledgment {
        cell,
        requirement: SettlementRequirement::Native,
        unsent: Vec::new(),
    }))
}

fn append_diagnostic(exchange: &mut Exchange, diagnostic: String) {
    match &mut exchange.finalization_error {
        Some(original) => {
            original.push('\n');
            original.push_str(&diagnostic);
        }
        None => exchange.finalization_error = Some(diagnostic),
    }
}
