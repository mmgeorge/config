//! End a failed or cancelled input: stop its provider work, close the exchange, report why.

mod baseline;

use tokio::task::JoinSet;

use super::*;
use crate::session::ExchangeOutcome;
use crate::session::checkpoint_settlement::{FinalCheckpointJob, FinalCheckpointResult};
use crate::session::failure_action::{BlockReason, FailureAction};
use crate::session::provider::threads::ThreadHandle;
use crate::session::services::StopResources;
use crate::session::turn_interrupt::TurnInterrupt;
use session_changes::SessionChanges;
use start::{ExchangeDraft, PreparedPrompt};

/// Preserve the first failure and any distinct cleanup or presentation failure.
pub(crate) struct ExchangeFailure {
    action: FailureAction,
    original: crate::HarnessError,
    cleanup: Option<ProviderError>,
    secondary: Vec<crate::HarnessError>,
    /// The provider keeps a stopped turn until the session acknowledges it.
    owes_acknowledgment: bool,
    /// The exchange has no usable opening checkpoint to compare against.
    baseline_missing: bool,
}

impl ExchangeFailure {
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

/// End the input after an error, keeping every later failure beside the first one.
pub(super) async fn end_failed_input(
    session: &SessionChanges,
    sends: JoinSet<Result<ProviderAttempt>>,
    resources: Option<StopResources>,
) -> Result<()> {
    if let Err(error) = close_failed_input(session, sends, resources).await {
        session
            .fail(move |_, failing| {
                failing
                    .failure
                    .secondary
                    .push(error.context("close failed input"));
                Ok(())
            })
            .await?;
    }
    session.apply(Session::finish_failed_input).await
}

async fn close_failed_input(
    session: &SessionChanges,
    sends: JoinSet<Result<ProviderAttempt>>,
    resources: Option<StopResources>,
) -> Result<()> {
    // An opening step can still hold the checkpoint this close needs.
    if !session
        .apply(|_, request| Ok(request.running().is_some()))
        .await?
    {
        session.wait_for_other_jobs().await?;
    }
    let work = session
        .fail_when(move |session, failing| {
            session.failed_provider_work(failing, resources.as_ref())
        })
        .await?;
    let ended = work.end(sends).await;
    session
        .fail(move |session, failing| session.record_provider_end(failing, ended))
        .await?;

    let baseline = session.fail(Session::take_failed_baseline).await?;
    let baseline = baseline.finish().await;
    session
        .fail(move |session, failing| session.save_failed_baseline(failing, baseline))
        .await?;

    if let Some(capture) = session.fail(Session::begin_failed_close).await? {
        let checkpoint = capture.run().await;
        session
            .fail(move |session, failing| session.save_failed_close(failing, checkpoint))
            .await?;
    }
    report_failure(session).await?;

    session.wait_for_other_jobs().await?;
    if let Some(acknowledgment) = session.fail(prepare_failed_acknowledgment).await? {
        let acknowledged = acknowledgment
            .run()
            .await
            .map_err(crate::HarnessError::from);
        session
            .fail(move |_, failing| {
                failing
                    .failure
                    .record(acknowledged, "acknowledge stopped turn");
                Ok(())
            })
            .await?;
    }
    Ok(())
}

/// Send earlier events first so the diagnostic is the last thing the editor receives.
async fn report_failure(session: &SessionChanges) -> Result<()> {
    let (events, updates) = session.fail(Session::prepare_failure_report).await?;
    let earlier = session.send(PendingUpdates::from_events(events)).await;
    let reported = match updates {
        Some(updates) => session.send(updates).await,
        None => Ok(()),
    };
    session
        .fail(move |_, failing| {
            failing.failure.record(earlier, "publish opening events");
            failing
                .failure
                .record(reported, "send editor updates after failure");
            Ok(())
        })
        .await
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
struct Failing<'a> {
    failure: &'a mut ExchangeFailure,
    input: &'a mut Input,
    /// Present when the input failed before its turn started.
    draft: Option<&'a mut ExchangeDraft>,
    running: Option<&'a mut RunningTurn>,
}

impl Failing<'_> {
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

impl SessionChanges {
    async fn fail<T: Send + 'static>(
        &self,
        change: impl FnOnce(&mut Session, &mut Failing<'_>) -> Result<T> + Send + 'static,
    ) -> Result<T> {
        self.apply(move |session, request| session.with_failing(request, change))
            .await
    }

    async fn fail_when<T: Send + 'static>(
        &self,
        mut change: impl FnMut(&mut Session, &mut Failing<'_>) -> Result<Option<T>> + Send + 'static,
    ) -> Result<T> {
        self.wait_until(move |session, request| session.with_failing(request, &mut change))
            .await
    }
}

impl Session {
    fn with_failing<T>(
        &mut self,
        request: &mut InputRequest,
        change: impl FnOnce(&mut Self, &mut Failing<'_>) -> Result<T>,
    ) -> Result<T> {
        let mut failure = request.failure.take().context("failure state missing")?;
        let (draft, running) = match &mut request.stage {
            InputStage::Opening(draft) => (Some(&mut **draft), None),
            InputStage::Turn { running, .. } => (None, Some(&mut **running)),
        };
        let result = change(
            self,
            &mut Failing {
                failure: &mut failure,
                input: &mut request.input,
                draft,
                running,
            },
        );
        request.failure = Some(failure);
        result
    }

    /// Change the failed exchange, whether or not its provider turn started.
    ///
    /// Return `None` when the input failed before it had an exchange.
    fn with_failed_exchange<T>(
        &mut self,
        failing: &mut Failing<'_>,
        change: impl FnOnce(&mut Self, &mut Arc<Exchange>, &mut Failing<'_>) -> Result<T>,
    ) -> Result<Option<T>> {
        if failing.running.is_some() {
            let mut active = self
                .exchange
                .take()
                .context("the failed turn has no exchange")?;
            let result = change(self, active.shared_mut(), failing);
            self.exchange = Some(active);
            return result.map(Some);
        }
        let Some(id) = failing.exchange_id() else {
            return Ok(None);
        };
        // An earlier exchange can still be closing, so this one may live only in the timeline.
        let Some(mut exchange) = self.timeline_exchange(id.as_str())? else {
            return Ok(None);
        };
        let result = change(self, &mut exchange, failing);
        self.retain_exchange(&mut ActiveExchange::new(exchange))?;
        result.map(Some)
    }

    /// Fail the input with the action its error calls for.
    pub(super) fn fail_input(
        &mut self,
        request: &mut InputRequest,
        error: crate::HarnessError,
    ) -> Result<ExchangeAction> {
        let action = match request.running() {
            Some(_) => FailureAction::input_error(&error),
            None => FailureAction::turn_start(&error),
        };
        self.fail_input_with(request, error, action)
    }

    /// Stop accepting work for the input and start its cleanup once.
    pub(super) fn fail_input_with(
        &mut self,
        request: &mut InputRequest,
        error: crate::HarnessError,
        mut action: FailureAction,
    ) -> Result<ExchangeAction> {
        if let Some(failure) = &mut request.failure {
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
            action = FailureAction::Interrupt;
            TurnCancelledError.into()
        } else {
            error
        };
        request.failure = Some(ExchangeFailure {
            action,
            original,
            cleanup: None,
            secondary: Vec::new(),
            owes_acknowledgment: false,
            baseline_missing: false,
        });
        let mut sends = JoinSet::new();
        if let InputStage::Turn { running, finished } = &mut request.stage {
            *finished = None;
            sends = running.turn.fail();
        }
        Ok(ExchangeAction::FailInput(sends))
    }

    /// Choose what to end once any Stop that ended an opening has reported its result.
    fn failed_provider_work(
        &mut self,
        failing: &mut Failing<'_>,
        resources: Option<&StopResources>,
    ) -> Result<Option<ProviderWork>> {
        let action = failing.failure.action;
        if let Some(running) = &failing.running {
            let turn = &running.turn;
            return Ok(Some(match action {
                FailureAction::Keep => ProviderWork::Nothing,
                FailureAction::Interrupt | FailureAction::Block(_) => ProviderWork::Turn {
                    interrupt: Box::new(TurnInterrupt::new(
                        turn.thread().clone(),
                        turn.scope().clone(),
                        None,
                        self.provider_handle(),
                        resources.cloned(),
                    )),
                    user_stop: turn.user_stop().clone(),
                },
                FailureAction::ReplaceSession => ProviderWork::Thread(turn.thread().clone()),
            }));
        }
        let Some(draft) = failing.draft.as_deref_mut() else {
            return Ok(Some(ProviderWork::Nothing));
        };
        let stop = draft.stop.as_ref().map(|stop| stop.status);
        if stop == Some(StopStatus::Pending) {
            return Ok(None);
        }
        if let Some(mut earlier) = draft.closing_exchange.take() {
            let recorded = self.record_close_error(&mut earlier, &failing.failure.original);
            failing
                .failure
                .record(recorded, "record an earlier exchange close failure");
        }
        let Some(prepared) = &draft.prepared_prompt else {
            return Ok(Some(ProviderWork::Nothing));
        };
        let rejected = prepared
            .submission
            .failed(format!("{:#}", failing.failure.original));
        failing.failure.record(rejected, "record rejected input");
        if failing.failure.cancelled() {
            let cancelled = prepared
                .submission
                .retire(None)
                .map(drop)
                .map_err(crate::HarnessError::from);
            failing
                .failure
                .record(cancelled, "cancel unsubmitted input");
        }
        if stop == Some(StopStatus::Confirmed) || action == FailureAction::Keep {
            return Ok(Some(ProviderWork::Nothing));
        }
        Ok(Some(ProviderWork::Opening {
            registry: self.provider_threads(),
            session_id: crate::session::provider::SessionId::from(self.info.id.as_str()),
        }))
    }

    fn record_provider_end(
        &mut self,
        failing: &mut Failing<'_>,
        ended: Result<(), ProviderError>,
    ) -> Result<()> {
        failing.failure.owes_acknowledgment = failing.running.is_some()
            && ended.is_ok()
            && matches!(
                failing.failure.action,
                FailureAction::Keep | FailureAction::Interrupt
            );
        failing.failure.cleanup = ended.err();
        if failing.running.is_some() {
            self.with_failed_exchange(failing, |session, exchange, failing| {
                let events = session.retire_agents(&exchange.id)?;
                failing.input.events.extend(events);
                Ok(())
            })?;
        }
        Ok(())
    }

    /// Finish the exchange's turns, then capture its workspace or close without a capture.
    fn begin_failed_close(
        &mut self,
        failing: &mut Failing<'_>,
    ) -> Result<Option<FinalCheckpointJob>> {
        let capture = self.with_failed_exchange(failing, |session, exchange, failing| {
            if exchange.is_finished() {
                return Ok(None);
            }
            let closing = session.close_failed_exchange(exchange, failing);
            if let Err(error) = &closing {
                append_diagnostic(
                    Arc::make_mut(exchange),
                    crate::error::display_error_chain(error),
                );
            }
            Ok(failing
                .failure
                .record(closing, "finalize failed exchange")
                .flatten())
        })?;
        Ok(capture.flatten())
    }

    fn close_failed_exchange(
        &mut self,
        exchange: &mut Arc<Exchange>,
        failing: &mut Failing<'_>,
    ) -> Result<Option<FinalCheckpointJob>> {
        let failure = &*failing.failure;
        let outcome = failure.outcome();
        let now_ms = self.clock.now_ms();
        let closing = Arc::make_mut(exchange);
        closing.begin_finalization(outcome, now_ms)?;
        if failure.baseline_missing {
            closing.finalization_error = Some(match failure.secondary.last() {
                Some(error) => format!("{error:#}"),
                None => "opening checkpoint unavailable".to_owned(),
            });
        } else if let Some(reason) = failure.reason() {
            closing.finalization_error = Some(reason);
        }
        closing.finish_open_turns(outcome, now_ms)?;
        if self.checkpoint.is_none() || failure.baseline_missing {
            self.save_failed_exchange(exchange, failing, None)?;
            return Ok(None);
        }
        self.prepare_final_checkpoint(closing, outcome).map(Some)
    }

    /// Save and show the closed exchange together, so no reader sees a saved failure still running.
    fn save_failed_exchange(
        &mut self,
        exchange: &mut Arc<Exchange>,
        failing: &mut Failing<'_>,
        checkpoint: Option<Result<FinalCheckpointResult>>,
    ) -> Result<()> {
        let outcome = failing.failure.outcome();
        self.save_close(Arc::make_mut(exchange), outcome, checkpoint, None)?;
        match self.update_shared_exchange(exchange) {
            Ok(patch) => failing.input.events.extend(patch.into_update()),
            Err(error) => tracing::warn!(%error, "could not present failed exchange"),
        }
        Ok(())
    }

    fn save_failed_close(
        &mut self,
        failing: &mut Failing<'_>,
        checkpoint: Result<FinalCheckpointResult>,
    ) -> Result<()> {
        self.with_failed_exchange(failing, |session, exchange, failing| {
            let saved = session.save_failed_exchange(exchange, failing, Some(checkpoint));
            failing.failure.record(saved, "close failed exchange");
            Ok(())
        })
        .map(drop)
    }

    /// Show the closed exchange and, unless the user cancelled it, the error.
    fn prepare_failure_report(
        &mut self,
        failing: &mut Failing<'_>,
    ) -> Result<(Vec<EditorUpdate>, Option<PendingUpdates>)> {
        let mut updates = Vec::new();
        match self.show_failed_exchange(failing) {
            Ok(patch) => updates.extend(patch.map(SessionUpdate::DocumentChanged)),
            Err(error) => tracing::warn!(%error, "could not present failed exchange"),
        }
        if let Some(discussion) = failing.input.question_discussion.take() {
            let finished = self.finish_question_discussion(discussion);
            failing.failure.record(finished, "restore question state");
        }
        // The transcript's cancelled heading reports a requested stop or reconfiguration.
        if !failing.failure.cancelled() {
            updates.push(self.failure_diagnostic(&failing.failure.original));
        }
        let updates = self.pending_updates(updates);
        let updates = failing
            .failure
            .record(updates, "collect editor updates after failure");
        Ok((std::mem::take(&mut failing.input.events), updates))
    }

    fn show_failed_exchange(
        &mut self,
        failing: &mut Failing<'_>,
    ) -> Result<Option<TimelineChange>> {
        let shown = self.with_failed_exchange(failing, |session, exchange, failing| {
            if failing.running.is_none() {
                session.release_exchange(&exchange.id);
            }
            let mut shown = session
                .timeline_exchange(&exchange.id)?
                .filter(|shown| shown.is_finished() && !exchange.is_finished())
                .unwrap_or_else(|| Arc::clone(exchange));
            session.update_shared_exchange(&mut shown)
        });
        failing.take_prepared();
        shown
    }

    fn failure_diagnostic(&self, error: &crate::HarnessError) -> SessionUpdate {
        SessionUpdate::Diagnostic {
            diagnostic: updates::DiagnosticView {
                kind: forge_provider_api::ProviderErrorKind::Unknown,
                message: forge_provider_api::SanitizedMessage::new(error.display_message())
                    .expect("host diagnostic is nonempty"),
                severity: updates::DiagnosticSeverity::Error,
                scope: crate::session::provider::EventScope::Binding {
                    thread_id: forge_provider_api::ThreadId::from(
                        crate::session::provider::ThreadIdentity::root(&self.info.id),
                    ),
                },
            },
        }
    }

    /// Record the task's failure and leave the reply for the caller.
    fn finish_failed_input(&mut self, request: &mut InputRequest) -> Result<()> {
        let mut failure = request.failure.take().context("failure state missing")?;
        let pausing = request
            .stop()
            .is_some_and(|stop| stop.reason == StopReason::Pause);
        if !pausing {
            let recorded = self.record_task_failure(request);
            failure.record(recorded, "record task failure");
        }
        if let Some(running) = request.running_mut() {
            // Release unsent steering so the queue can reclaim it before reconfiguration.
            running.turn.discard_unsent_steering();
            if let Err(error) = running.turn.finish_cancelled_tools() {
                if failure.action != FailureAction::Block(BlockReason::Storage) {
                    failure.action = FailureAction::Block(BlockReason::Host);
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
            let code = if pausing {
                "turn_reconfigured"
            } else {
                "turn_cancelled"
            };
            request.ending = Some(InputEnding::Reply(Box::new(ExchangeResult {
                response: Err(ProtocolError::new(code, failure.original.to_string())),
                event: std::mem::take(&mut request.input.events),
            })));
        } else {
            let (error, action) = failure.into_error();
            request.ending = Some(InputEnding::Error(error, action));
        }
        Ok(())
    }

    fn record_task_failure(&mut self, request: &InputRequest) -> Result<()> {
        use crate::session::input::InputKind;
        let permit = match (request.running(), &request.input.kind) {
            (Some(running), _) => running.plan.task.as_ref().map(|task| task.permit.clone()),
            (
                None,
                InputKind::TaskEntry { revision, .. } | InputKind::TaskFollowUp { revision, .. },
            ) => self
                .tasks
                .current()?
                .filter(|task| &task.revision == revision)
                .map(|task| task.permit()),
            _ => None,
        };
        if let Some(permit) = permit {
            let _ = self.tasks.record_exchange_failure(
                &mut self.store,
                &permit,
                self.clock.now_ms(),
            )?;
        }
        Ok(())
    }
}

/// Acknowledge a turn the provider stopped cleanly. A closed thread owes nothing.
fn prepare_failed_acknowledgment(
    _: &mut Session,
    failing: &mut Failing<'_>,
) -> Result<Option<TurnAcknowledgment>> {
    let Some(running) = failing
        .running
        .as_ref()
        .filter(|_| failing.failure.owes_acknowledgment)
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
    let owed = failing
        .failure
        .record(owed, "read stopped turn for acknowledgment");
    Ok((owed == Some(true)).then(|| TurnAcknowledgment {
        cell,
        requirement: SettlementRequirement::Native,
        unsent: Vec::new(),
    }))
}

impl ExchangeFailure {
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

    fn into_error(self) -> (crate::HarnessError, FailureAction) {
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

fn append_diagnostic(exchange: &mut Exchange, diagnostic: String) {
    match &mut exchange.finalization_error {
        Some(original) => {
            original.push('\n');
            original.push_str(&diagnostic);
        }
        None => exchange.finalization_error = Some(diagnostic),
    }
}
