//! Track an active turn until the session publishes its reply.

use super::*;

/// Track whether Stop can still prevent the provider from receiving the input.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum SendStage {
    /// The input is still marked `Prepared` and can be stopped before sending.
    Unsent,
    /// The provider may have received the input, but has not confirmed the turn started.
    InFlight,
    /// The send ended without confirmation. Retire the provider and fail the turn.
    Lost,
    /// The provider started this turn or no send remains.
    Settled,
}

/// Keep the input and turn state until the session processes the provider result.
pub(crate) enum ForegroundTurn {
    Starting(Box<TurnStart>),
    Active {
        phase: TurnPhase,
        transaction: Box<RunningTurn>,
        start: Box<TurnStart>,
    },
    Done(ForegroundResult),
    /// The session is replacing the current stage synchronously.
    Transitioning,
}

/// A native retry can run while the turn still holds data from its first settlement.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(crate) enum TurnPhase {
    Running,
    Finalizing,
}

impl ForegroundTurn {
    /// Extract the result once the foreground turn has settled.
    pub(crate) fn into_result(self) -> Result<ForegroundResult> {
        match self {
            Self::Done(result) => Ok(result),
            Self::Starting(_) | Self::Active { .. } | Self::Transitioning => {
                crate::error::bail!("foreground dispatch has not settled")
            }
        }
    }

    /// Get the provider turn while it can still receive native work.
    pub(crate) fn running(&self) -> Option<&RunningTurn> {
        match self {
            Self::Active { phase: TurnPhase::Running, transaction, .. } => Some(transaction),
            _ => None,
        }
    }


    /// Release a callback observer on failure while retaining its mutation evidence for recovery.
    pub(crate) fn reject_callbacks(&mut self) {
        let transaction = match self {
            Self::Active { transaction, .. } => transaction,
            Self::Starting(_) | Self::Done(_) | Self::Transitioning => return,
        };
        transaction.reject_callbacks();
    }

    /// Get the committed exchange still owned by this foreground.
    pub(crate) fn exchange(&self) -> Option<&Exchange> {
        match self {
            Self::Active { transaction, .. } => {
                Some(transaction.context.exchange.record())
            }
            Self::Starting(_) | Self::Done(_) | Self::Transitioning => None,
        }
    }

    /// Get the exact submission prepared for a replacement foreground.
    pub(crate) fn prepared_submission(
        &self,
    ) -> Option<&Arc<crate::session::provider::submission::Submission>> {
        let Self::Starting(start) = self else {
            return None;
        };
        start
            .staged_turn
            .as_ref()
            .map(|staged| &staged.submission)
    }

    /// Check whether the session has asked the provider to stop this turn.
    pub(crate) fn collection_requested(&self) -> bool {
        match self {
            Self::Starting(start) => start.stop_requested(),
            Self::Active { transaction, .. } => {
                transaction.collection.is_some()
            }
            Self::Done(_) | Self::Transitioning => false,
        }
    }

    /// Get the latest provider call for this turn.
    pub(crate) fn invocation_scope(
        &self,
    ) -> Result<Option<crate::session::provider::InvocationScope>, ProviderError> {
        let transaction = match self {
            Self::Active { transaction, .. } => transaction,
            Self::Starting(_) => return Ok(None),
            Self::Done(_) | Self::Transitioning => return Ok(None),
        };
        let scope = transaction
            .engine
            .active_invocation_scope()?
            .unwrap_or_else(|| transaction.context.scope.clone());
        if scope.thread_id() != transaction.context.scope.thread_id()
            || scope.exchange_id != transaction.context.scope.exchange_id
        {
            return Err(ProviderError::from(
                forge_provider_api::ProviderOperationError::new(
                    forge_provider_api::ProviderOperation::TurnInterrupt,
                    forge_provider_api::ProviderErrorKind::WrongInvocation,
                ),
            ));
        }
        Ok(Some(scope))
    }

    /// Admit steering only while this foreground can still consume native input.
    pub(crate) fn accepts_steering(&self) -> bool {
        self.running().is_some_and(RunningTurn::accepts_steering)
    }

    /// Allow the provider to send input for this turn.
    pub(crate) fn authorize_submission(&mut self) {
        match self {
            Self::Active { transaction, .. } => {
                if transaction.collection.is_none() && !transaction.failure_cleanup_active {
                    transaction.native.start();
                }
            }
            Self::Starting(_) | Self::Done(_) | Self::Transitioning => {}
        }
    }

    /// Get the session update sink for this turn.
    pub(crate) fn publication_sink(&self) -> Result<updates::SessionUpdateSink> {
        match self {
            Self::Starting(start)
            | Self::Active { start, .. } => start
                .sink
                .clone()
                .context("foreground publication sink is detached"),
            Self::Done(_) | Self::Transitioning => {
                crate::error::bail!("foreground publication owner is unavailable")
            }
        }
    }

    /// Check whether the foreground permits restoring its prompt.
    fn can_restore_prompt(&self) -> bool {
        match self {
            Self::Active { transaction, .. } => transaction
                .context
                .runtime
                .as_ref()
                .is_some_and(|runtime| runtime.can_restore_prompt),
            Self::Starting(_) | Self::Done(_) | Self::Transitioning => false,
        }
    }

    /// Restore the opening prompt only if the provider has not started sending it.
    pub(crate) fn stop_unsent_prompt(
        &self,
    ) -> Result<Option<(String, forge_provider_api::SubmissionId)>> {
        let submission = match self {
            Self::Starting(start) => start
                .staged_turn
                .as_ref()
                .map(|staged| &staged.submission)
                .or(start.input_submission.as_ref()),
            Self::Active { transaction, .. }
                if self.can_restore_prompt() || self.send_stage() == SendStage::Unsent =>
            {
                transaction.request.submission.as_ref()
            }
            Self::Active { .. }
            | Self::Done(_)
            | Self::Transitioning => None,
        };
        let Some(submission) = submission else {
            return Ok(None);
        };
        let record = submission.record()?;
        if !record.belongs_to_queue() || record.task_receipt.is_some() {
            return Ok(None);
        }
        let Some(input_id) = &record.input_message_id else {
            return Ok(None);
        };
        let retirement = submission.retire_prepared_for_restoration(&record.attempt_id)?;
        Ok(
            (retirement == crate::session::provider::submission::SubmissionRetirement::Cancelled)
                .then(|| (input_id.clone(), submission.receipt_id().clone())),
        )
    }

    /// Get how far this turn's provider send has progressed.
    pub(crate) fn send_stage(&self) -> SendStage {
        match self {
            Self::Starting(_) => SendStage::Unsent,
            Self::Active { transaction, .. } => {
                match transaction.request.send_tracker.observer().current() {
                    // Without a readable `Prepared` record, the adapter may already be sending.
                    Ok(None) => match transaction
                        .request
                        .submission
                        .as_ref()
                        .map(|submission| submission.record())
                    {
                        Some(Ok(record))
                            if matches!(
                                record.send_state,
                                crate::session::provider::submission::SubmissionStatus::Prepared
                            ) =>
                        {
                            SendStage::Unsent
                        }
                        Some(Ok(_) | Err(_)) | None => SendStage::InFlight,
                    },
                    // The confirmation is the adapter's own report that it handed the input to
                    // the provider. An interrupt may arrive before the provider begins the
                    // accepted turn. Wait for this invocation's own start or finalization,
                    // even if the exchange already contains previous turns.
                    Ok(Some(_))
                        if self.running().is_some()
                            && self.invocation_scope().ok().flatten().is_none_or(|scope| {
                                transaction.context.runtime.is_some()
                                    && !transaction
                                        .context
                                        .exchange
                                        .record()
                                        .has_invocation(&scope)
                            }) =>
                    {
                        SendStage::InFlight
                    }
                    Ok(Some(_)) => SendStage::Settled,
                    Err(_) => SendStage::Lost,
                }
            }
            Self::Done(_) | Self::Transitioning => SendStage::Settled,
        }
    }

    /// Determine whether Stop leaves this foreground with a possible native send but no checkpoint.
    pub(crate) fn stop_unrecorded_provider_work(&self) -> bool {
        if self.send_stage() == SendStage::Unsent {
            return false;
        }
        let Self::Active { transaction, .. } = self
        else {
            return true;
        };
        let Some(scope) = self.invocation_scope().ok().flatten() else {
            return true;
        };
        !transaction
            .context
            .exchange
            .record()
            .turn
            .iter()
            .any(|turn| {
                turn.provider().scope == scope
                    && turn
                        .completed()
                        .is_some_and(|completed| completed.result().checkpoint_id().is_some())
            })
    }

    /// Get the provider call and its send confirmation once the call has started.
    pub(crate) fn send_observer(
        &self,
    ) -> Option<(
        crate::session::provider::InvocationScope,
        crate::session::provider::SendObserver,
    )> {
        match self {
            Self::Active { transaction, .. } => Some((
                transaction.context.scope.clone(),
                transaction.request.send_tracker.observer(),
            )),
            Self::Starting(_) | Self::Done(_) | Self::Transitioning => None,
        }
    }

    /// Poll the owned phase without retaining the session state lock.
    pub(crate) async fn next(&mut self) -> Result<ForegroundSignal> {
        match self {
            Self::Starting(start) => start.next().await,
            Self::Active { phase: TurnPhase::Running, transaction, .. } => transaction.next().await,
            Self::Active { phase: TurnPhase::Finalizing, transaction, .. } => {
                if let Some(signal) = transaction.finalization_signal()? {
                    return Ok(signal);
                }
                transaction.next().await
            }
            Self::Done(_) => crate::error::bail!("settled foreground dispatch cannot be polled"),
            Self::Transitioning => {
                crate::error::bail!("foreground dispatch is transferring ownership")
            }
        }
    }
}

/// The task and entry that started a provider turn. User changes invalidate its permit.
pub(in crate::session) struct TurnTask {
    pub(in crate::session) permit: crate::session::tasks::TaskPermit,
    pub(in crate::session) entry_id: Option<crate::session::tasks::TaskInputId>,
}

impl From<&crate::session::tasks::Task> for TurnTask {
    fn from(task: &crate::session::tasks::Task) -> Self {
        Self {
            permit: task.permit(),
            entry_id: task.entry.as_ref().map(|entry| entry.id.clone()),
        }
    }
}

/// Keep the active exchange and its task selection together across provider calls.
pub(crate) struct TurnContext {
    pub(in crate::session) scope: crate::session::provider::InvocationScope,
    pub(in crate::session) pending_message_ids: Arc<[String]>,
    pub(in crate::session) exchange: ActiveExchange,
    pub(in crate::session) runtime: Option<ExchangeRuntime>,
    pub(in crate::session) task: Option<TurnTask>,
}

/// Own all resources polled during one foreground request outside the session state lock.
pub(crate) struct RunningTurn {
    /// Keep the live todo read and its rows with this foreground alone.
    pub(in crate::session) todos: Option<todos::TodoRefresh>,
    pub(crate) callbacks:
        tokio::sync::mpsc::Receiver<crate::session::provider::CallbackRequest>,
    pub(crate) callback: Option<tool_callback::PendingCallback>,
    pub(crate) context: TurnContext,
    pub(crate) request: ProviderRequest,
    pub(crate) mode: PromptMode,
    pub(crate) settlement: Arc<crate::session::provider::threads::SettlementCell>,
    pub(crate) _repository_lease: crate::session::tools::repository::RepositoryToolLease,
    pub(crate) _inspection_lease: crate::session::tools::session::InspectionLease,
    pub(crate) _lsp_lease: crate::session::tools::lsp::LspLease,
    pub(in crate::session) native: ProviderCall,
    pub(crate) collection: Option<ForegroundCollection>,
    pub(crate) provider_event_sink: HarnessEventSink,
    pub(crate) engine: Arc<crate::session::provider::threads::ThreadHandle>,
    pub(crate) steering: ProviderSteering,
    pub(crate) question_changes: tokio::sync::watch::Receiver<u64>,
    pub(crate) execution_receiver:
        Option<tokio::sync::mpsc::Receiver<plan_execution::ExecutionControl>>,
    pub(in crate::session) pending_execution_phase:
        Option<Box<plan_execution::PendingExecutionPhase>>,
    pub(crate) callback_permit: Option<crate::session::tasks::TaskCallbackPermit>,
    pub(in crate::session) user_publication: Option<Arc<tokio::sync::Notify>>,
    pub(crate) session_events: Arc<crate::session::provider::threads::EventQueue>,
    pub(crate) update_sink: Option<updates::SessionUpdateSink>,
    pub(crate) scan_interval: tokio::time::Interval,
    pub(crate) execution_id: Option<String>,
    pub(crate) question_enabled: bool,
    pub(crate) question_stop_pending: bool,
    pub(crate) question_override: Option<TurnReport>,
    pub(crate) withdrawn_input: Option<forge_provider_api::CoveredInput>,
    pub(crate) retraction_boundary: Option<(
        crate::session::provider::InvocationScope,
        forge_provider_api::CheckpointId,
    )>,
    pub(crate) _check_lease: crate::session::checks::CheckToolLease,
    pub(crate) pending_session_observations: std::collections::VecDeque<QueueItem>,
    /// Keeps the session-wide intake off `session_events` while this foreground consumes it,
    /// so the inbox has one consumer and a native child's events apply in native order.
    pub(crate) event_claim: Option<crate::session::provider::threads::ForegroundClaim>,
    pub(crate) observation_publication_in_flight: bool,
    pub(crate) finalization: Option<Box<super::settlement::ForegroundFinalization>>,
    pub(crate) failure_cleanup_active: bool,
    pub(crate) draining_events: bool,
    pub(crate) failure: Option<super::failure::ForegroundFailure>,
    pub(crate) failure_secondary: Vec<crate::HarnessError>,
}

impl RunningTurn {
    fn finalization_signal(&mut self) -> Result<Option<ForegroundSignal>> {
        let finalization = self.finalization.as_mut();
        if finalization
            .as_ref()
            .is_some_and(|phase| phase.goal_waiting_questions)
        {
            self.question_enabled = true;
        }
        if self.failure_cleanup_active || self.observation_publication_in_flight {
            return Ok(None);
        }
        if !self.pending_session_observations.is_empty() {
            return Ok(Some(ForegroundSignal::SessionObservationsReady));
        }
        let Some(finalization) = finalization else {
            return Ok(None);
        };
        use super::settlement::FinalizationPhase;
        if finalization.phase() == FinalizationPhase::WaitingBackgroundTerminal
            && !self.session_events.has_pending()?
            && finalization.take_background_close(self.context.exchange.record())
        {
            return Ok(Some(ForegroundSignal::PublicationDrained));
        }
        Ok(finalization.next_signal())
    }

    /// Resolve callback waiters before collecting their native invocation, retaining durable effects.
    pub(crate) fn reject_callbacks(&mut self) {
        if let Some(live) = self.callback.as_mut() {
            live.reply();
        }
        self.callbacks.close();
        while let Ok(request) = self.callbacks.try_recv() {
            request.reject(ProviderError::Cancelled);
        }
    }

    /// Keep periodic observations out of collection, review, and phase settlement.
    pub(in crate::session) fn plan_scan_hold(&self) -> Option<plan_execution::ScanDiscard> {
        if self.pending_execution_phase.is_some() {
            Some(plan_execution::ScanDiscard::PhasePending)
        } else if self.collection.is_some() {
            Some(plan_execution::ScanDiscard::Collecting)
        } else if !self.native.is_active() || self.finalization.is_some() {
            Some(plan_execution::ScanDiscard::TurnFinishing)
        } else {
            None
        }
    }

    /// Stop accepting steering once the provider has replied.
    pub(crate) fn accepts_steering(&self) -> bool {
        self.native.is_active()
    }

    /// Wait for one source without retaining the session state or presentation lock.
    pub(crate) async fn next(&mut self) -> Result<ForegroundSignal> {
        loop {
            if self.failure_cleanup_active {
                // Retained events wait for their preceding publication's acknowledgment.
                // Re-selecting a ready failed inbox would starve that publication's job.
                if !self.observation_publication_in_flight
                    && !self.pending_session_observations.is_empty()
                {
                    return Ok(ForegroundSignal::SessionObservationsReady);
                }
                tokio::select! {
                    checkpoint = async {
                        match self.context.runtime.as_mut().and_then(|runtime| runtime.checkpoint.as_mut()) {
                            Some(task) => (&mut task.0).await.context("checkpoint worker failed").and_then(|result| result.map_err(crate::error::HarnessError::from)),
                            None => std::future::pending().await,
                        }
                    } => return Ok(ForegroundSignal::Checkpoint(checkpoint)),
                    event = self.native.events.recv(), if self.native.stream_open && !self.observation_publication_in_flight && self.pending_session_observations.len() < forge_protocol::MAX_PENDING_FRAMES => match event {
                        Ok(Some(event)) => return Ok(ForegroundSignal::ProviderEvent(event)),
                        Ok(None) => { self.native.stream_open = false; continue; }
                        Err(error) => { self.native.stream_open = false; return Ok(ForegroundSignal::JobFailed(error.into())); }
                    },
                    ready = self.session_events.notified(), if self.draining_events && !self.observation_publication_in_flight && self.pending_session_observations.len() < forge_protocol::MAX_PENDING_FRAMES => match ready {
                        Ok(()) => return Ok(ForegroundSignal::SessionObservationsReady),
                        Err(_) => { self.draining_events = false; self.event_claim = None; continue; }
                    },
                    else => std::future::pending::<()>().await,
                }
                continue;
            }
            if !self.observation_publication_in_flight
                && !self.pending_session_observations.is_empty()
            {
                return Ok(ForegroundSignal::SessionObservationsReady);
            }
            if !self.observation_publication_in_flight
                && !self.question_stop_pending
                && self.steering.pending.is_empty()
                && self.native.has_reply()
            {
                // A bounded staging window is not the entire accepted observation prefix.
                // Recheck both queues before exposing a deferred provider result.
                if let Some(event) = self.native.events.try_next()? {
                    self.pending_session_observations.push_back(event);
                    return Ok(ForegroundSignal::SessionObservationsReady);
                }
                if self.session_events.has_pending()? {
                    return Ok(ForegroundSignal::SessionObservationsReady);
                }
                return Ok(ForegroundSignal::ProviderReady);
            }
            let cancellation = self.native.cancellation.clone();
            tokio::select! {
                biased;
                request = self.callbacks.recv(), if self.callback.is_none() && !self.callbacks.is_closed() => {
                    if let Some(request) = request { return Ok(ForegroundSignal::ToolCallback(Box::new(request))); }
                }
                () = self.steering.pending.changed.notified(), if self.native.has_reply() => continue,
                () = cancellation.cancelled(), if self.collection.is_none() => return Ok(ForegroundSignal::Cancelled),
                changed = self.question_changes.changed(), if self.question_enabled => {
                    changed.context("question updates ended during the turn")?;
                    return Ok(ForegroundSignal::QuestionChanged);
                }
                checkpoint = async {
                    match self.context.runtime.as_mut().and_then(|runtime| runtime.checkpoint.as_mut()) {
                        Some(task) => (&mut task.0).await.context("checkpoint worker failed").and_then(|result| result.map_err(crate::error::HarnessError::from)),
                        None => std::future::pending().await,
                    }
                } => return Ok(ForegroundSignal::Checkpoint(checkpoint)),
                () = async {
                    if let Some(publication) = &self.user_publication {
                        publication.notified().await;
                    }
                }, if self.user_publication.is_some() => {
                    self.user_publication = None;
                    continue;
                }
                input = self.steering.active.receive(), if self.user_publication.is_none() && self.steering.deferred.is_empty() && !self.native.has_reply() => {
                    let input = input.context("parent input receiver closed")?;
                    return Ok(ForegroundSignal::UserInput(input));
                }
                control = async {
                    match self.execution_receiver.as_mut() {
                        Some(receiver) => receiver.recv().await,
                        None => std::future::pending().await,
                    }
                } => match control {
                    Some(control) => return Ok(ForegroundSignal::ExecutionControl(control)),
                    None => self.execution_receiver = None,
                },
                _ = self.scan_interval.tick(), if self.execution_id.is_some() && self.plan_scan_hold().is_none() => return Ok(ForegroundSignal::PlanScan),
                () = todos::read(&mut self.todos), if !self.observation_publication_in_flight => return Ok(ForegroundSignal::TodosRead),
                native = self.native.next(), if self.native.is_active() && !self.observation_publication_in_flight && self.pending_session_observations.len() < forge_protocol::MAX_PENDING_FRAMES => return native,
                ready = self.session_events.notified(), if !self.observation_publication_in_flight && self.pending_session_observations.len() < forge_protocol::MAX_PENDING_FRAMES => { ready?; return Ok(ForegroundSignal::SessionObservationsReady); }
                error = updates::failed(self.update_sink.as_ref()) => return Ok(ForegroundSignal::PublicationFailed(error)),
            }
        }
    }
}

impl Session {
    /// Collect session updates for one operation, then restore the previous sink.
    pub(crate) fn with_publication_sink<T>(
        &mut self,
        sink: &updates::SessionUpdateSink,
        apply: impl FnOnce(&mut Self) -> Result<T>,
    ) -> Result<T> {
        let previous = self.event_sink.replace(sink.clone());
        let result = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| apply(self)));
        self.event_sink = previous;
        match result {
            Ok(result) => result,
            Err(panic) => std::panic::resume_unwind(panic),
        }
    }
}
