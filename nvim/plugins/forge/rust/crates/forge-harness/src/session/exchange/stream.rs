//! Admit one input and poll its provider events without holding the session lock.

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

/// Track one admitted input from its first edit through the last provider reply.
pub(crate) struct InputRequest {
    pub(in crate::session) start: Box<InputStart>,
    pub(in crate::session) stream: Option<Box<ProviderStream>>,
}

impl InputRequest {
    pub(in crate::session) fn new(start: Box<InputStart>) -> Self {
        Self { start, stream: None }
    }

    /// Get the stream while it can still receive input.
    pub(crate) fn running(&self) -> Option<&ProviderStream> {
        self.stream.as_deref().filter(|stream| !stream.finishing())
    }

    pub(crate) fn reject_callbacks(&mut self) {
        if let Some(stream) = self.stream.as_mut() {
            stream.reject_callbacks();
        }
    }

    pub(crate) fn prepared_submission(
        &self,
    ) -> Option<&Arc<provider::submission::Submission>> {
        self.start.prepared_prompt.as_ref().map(|prompt| &prompt.submission)
    }

    pub(crate) fn stop_requested(&self) -> bool {
        self.start.stop_requested() || self.stream.as_ref().is_some_and(|stream| stream.collection.is_some())
    }

    /// Prefer the exact native invocation, including a retry started since the last event.
    pub(crate) fn invocation_scope(&self) -> Result<Option<provider::InvocationScope>, ProviderError> {
        let Some(stream) = &self.stream else { return Ok(None) };
        let scope = stream.engine.active_invocation_scope()?.unwrap_or_else(|| stream.scope.clone());
        if scope.thread_id() != stream.scope.thread_id() || scope.exchange_id != stream.scope.exchange_id {
            return Err(ProviderError::from(
                forge_provider_api::ProviderOperationError::new(
                    forge_provider_api::ProviderOperation::TurnInterrupt,
                    forge_provider_api::ProviderErrorKind::WrongInvocation,
                ),
            ));
        }
        Ok(Some(scope))
    }

    pub(crate) fn accepts_steering(&self) -> bool {
        self.stream.as_ref().is_some_and(|stream| stream.state.is_active())
    }

    /// Start only after the session has applied pending Stop and configuration commands.
    pub(crate) fn send_prompt(&mut self) {
        if !self.start.stop_requested() && self.start.failure.is_none()
            && let Some(stream) = self.stream.as_mut()
            && stream.collection.is_none() && stream.failure.is_none()
        {
            stream.send();
        }
    }

    pub(crate) fn update_sink(&self) -> Result<updates::SessionUpdateSink> {
        self.start.sink.clone().context("input no longer accepts updates")
    }

    /// Restore the opening prompt only if the provider has not started sending it.
    pub(crate) fn stop_unsent_prompt(
        &self,
        can_restore: bool,
    ) -> Result<Option<(String, forge_provider_api::SubmissionId)>> {
        let submission = match &self.stream {
            None => self.prepared_submission().or(self.start.input_submission.as_ref()),
            Some(stream) if can_restore || self.send_stage() == SendStage::Unsent => {
                stream.prompt.request.submission.as_ref()
            }
            Some(_) => None,
        };
        let Some(submission) = submission else { return Ok(None) };
        let record = submission.record()?;
        if !record.belongs_to_queue() || record.task_receipt.is_some() {
            return Ok(None);
        }
        let Some(input_id) = &record.input_message_id else { return Ok(None) };
        let retirement = submission.retire_prepared_for_restoration(&record.attempt_id)?;
        Ok((retirement == provider::submission::SubmissionRetirement::Cancelled)
            .then(|| (input_id.clone(), submission.receipt_id().clone())))
    }

    /// Distinguish an unsent prompt from one the provider could already be processing.
    pub(crate) fn send_stage(&self) -> SendStage {
        let Some(stream) = &self.stream else { return SendStage::Unsent };
        let request = &stream.prompt.request;
        match request.send_tracker.subscribe().current() {
            Ok(None) => match request.submission.as_ref().map(|submission| submission.record()) {
                Some(Ok(record)) if matches!(record.send_state, provider::submission::SubmissionStatus::Prepared) => SendStage::Unsent,
                _ => SendStage::InFlight,
            },
            // A confirmed send can precede the start event for this specific invocation.
            Ok(Some(_)) if !stream.finishing()
                && self.invocation_scope().ok().flatten().is_none_or(|scope| {
                    SessionTimeline::lock(&stream.timeline).ok()
                        .is_none_or(|timeline| timeline.exchange(scope.exchange_id.as_str())
                            .is_none_or(|exchange| !exchange.has_invocation(&scope)))
                }) => SendStage::InFlight,
            Ok(Some(_)) => SendStage::Settled,
            Err(_) => SendStage::Lost,
        }
    }

    /// Determine whether Stop must still collect a late native checkpoint.
    pub(crate) fn needs_checkpoint(&self, exchange: Option<&Exchange>) -> bool {
        if self.send_stage() == SendStage::Unsent {
            return false;
        }
        let Some(scope) = self.invocation_scope().ok().flatten() else { return true };
        !exchange.is_some_and(|exchange| exchange.turn.iter().any(|turn| {
            turn.provider().scope == scope
                && turn.completed().is_some_and(|completed| completed.result().checkpoint_id().is_some())
        }))
    }

    pub(crate) fn send_confirmation(
        &self,
    ) -> Option<(provider::InvocationScope, provider::SendConfirmationReceiver)> {
        let stream = self.stream.as_ref()?;
        Some((stream.scope.clone(), stream.prompt.request.send_tracker.subscribe()))
    }

    /// Wait for one event without holding the session lock.
    pub(crate) async fn next(&mut self) -> Result<ExchangeEvent> {
        let Some(stream) = self.stream.as_mut() else {
            return self.start.next().await;
        };
        let reporting_failure = self.start.failure.is_some();
        if stream.finishing() && !reporting_failure
            && let Some(event) = stream.finalization_signal()?
        {
            return Ok(event);
        }
        stream.next(reporting_failure).await
    }
}

/// The task and entry that started a provider turn. User changes invalidate its permit.
pub(in crate::session) struct PromptTask {
    pub(in crate::session) permit: crate::task::TaskPermit,
    pub(in crate::session) entry_id: Option<crate::task::TaskInputId>,
}

impl From<&crate::task::Task> for PromptTask {
    fn from(task: &crate::task::Task) -> Self {
        Self {
            permit: task.permit(),
            entry_id: task.entry.as_ref().map(|entry| entry.id.clone()),
        }
    }
}

/// Own all resources polled during one input request outside the session state lock.
pub(crate) struct ProviderStream {
    /// Keep the live todo read and its rows with this request alone.
    pub(in crate::session) todos: Option<todos::TodoRefresh>,
    pub(crate) callbacks:
        tokio::sync::mpsc::Receiver<crate::session::provider::CallbackRequest>,
    pub(crate) callback: Option<tool_callback::PendingCallback>,
    pub(in crate::session) scope: provider::InvocationScope,
    pub(in crate::session) task: Option<PromptTask>,
    pub(super) timeline: Arc<std::sync::Mutex<SessionTimeline>>,
    pub(super) submissions: Arc<provider::submission::SubmissionStore>,
    pub(super) checkpoint: Option<checkpoints::CheckpointTask>,
    pub(crate) prompt: ProviderPrompt,
    pub(crate) settlement: Arc<crate::session::provider::threads::SettlementCell>,
    pub(crate) _repository_lease: crate::session::tools::repository::RepositoryToolLease,
    pub(crate) _inspection_lease: crate::session::tools::session::InspectionLease,
    pub(crate) _lsp_lease: crate::session::tools::lsp::LspLease,
    pub(in crate::session) events: provider::events::HarnessEventStream,
    pub(super) stream_open: bool,
    pub(in crate::session) cancellation: Arc<TurnCancellationSignal>,
    pub(super) tool_admission: Arc<provider::tool_admission::ToolAdmission>,
    pub(super) state: PromptState,
    pub(crate) collection: Option<StopReason>,
    pub(crate) provider_event_sink: HarnessEventSink,
    pub(crate) engine: Arc<crate::session::provider::threads::ThreadHandle>,
    pub(crate) steering: ProviderSteering,
    pub(crate) question_changes: tokio::sync::watch::Receiver<u64>,
    pub(crate) plan_tool_requests:
        Option<tokio::sync::mpsc::Receiver<plan_execution::PlanToolRequest>>,
    pub(in crate::session) pending_execution_phase:
        Option<Box<plan_execution::PendingExecutionPhase>>,
    pub(crate) callback_permit: Option<crate::session::tasks::TaskCallbackPermit>,
    pub(in crate::session) steering_sent: Option<Arc<tokio::sync::Notify>>,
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
    pub(crate) pending_events: std::collections::VecDeque<QueueItem>,
    /// Read native child events in order without racing the idle session reader.
    pub(crate) event_claim: Option<crate::session::provider::threads::EventQueueClaim>,
    pub(crate) sending_events: bool,
    pub(crate) finalization: Option<Box<super::finish::ExchangeFinish>>,
    pub(crate) draining_events: bool,
    pub(crate) failure: Option<super::failure::ExchangeFailure>,
}

impl ProviderStream {
    /// Restore a cancelled draft only when the caller requested it and the exchange allows it.
    pub(super) fn should_restore_prompt(&self, active: &ActiveExchange) -> bool {
        active.can_restore_prompt
            && matches!(
                self.collection,
                Some(StopReason::Cancel(
                    crate::session::command::CancelledInputPolicy::RestoreIfUnconsumed
                ))
            )
    }

    pub(in crate::session) fn finishing(&self) -> bool {
        self.finalization.is_some() && !self.state.is_active() && !self.state.has_reply()
    }

    /// Keep invocation events even if the session event queue fails.
    pub(in crate::session) fn drain_events(&mut self) -> Result<()> {
        let mut failure = None;
        while self.stream_open
            && self.pending_events.len() < forge_protocol::MAX_PENDING_FRAMES
        {
            match self.events.try_next() {
                Ok(Some(event)) => {
                    crate::session::provider::events::QueueItem::retain_in(
                        &mut self.pending_events,
                        event,
                    );
                }
                Ok(None) => break,
                Err(error) => {
                    self.stream_open = false;
                    failure = Some(crate::error::HarnessError::from(error));
                    break;
                }
            }
        }
        let remaining = forge_protocol::MAX_PENDING_FRAMES
            .saturating_sub(self.pending_events.len());
        if remaining != 0 && (self.failure.is_none() || self.draining_events)
        {
            match self.session_events.drain_up_to(remaining) {
                Ok(events) => {
                    if events.is_empty() && self.session_events.is_closed() {
                        self.draining_events = false;
                        self.event_claim = None;
                    }
                    for event in events {
                        crate::session::provider::events::QueueItem::retain_in(
                            &mut self.pending_events,
                            event,
                        );
                    }
                }
                Err(error) => {
                    self.draining_events = false;
                    self.event_claim = None;
                    failure = Some(match failure {
                        Some(native) => native.with_secondary(
                            crate::HarnessError::from(error)
                                .context("session event drain failed"),
                        ),
                        None => crate::error::HarnessError::from(error),
                    });
                }
            }
        }
        failure.map_or(Ok(()), Err)
    }

    fn finalization_signal(&mut self) -> Result<Option<ExchangeEvent>> {
        let finalization = self.finalization.as_mut();
        if finalization
            .as_ref()
            .is_some_and(|phase| phase.goal_waiting_questions)
        {
            self.question_enabled = true;
        }
        if self.failure.is_some() || self.sending_events {
            return Ok(None);
        }
        if !self.pending_events.is_empty() {
            return Ok(Some(ExchangeEvent::EventsReady));
        }
        let Some(finalization) = finalization else {
            return Ok(None);
        };
        use super::finish::FinalizationPhase;
        if finalization.phase() == FinalizationPhase::WaitingBackgroundTerminal
            && !self.session_events.has_pending()?
            && let Some(exchange) = SessionTimeline::lock(&self.timeline)?.exchange(self.scope.exchange_id.as_str())
            && finalization.take_background_close(exchange)
        {
            return Ok(Some(ExchangeEvent::UpdatesDrained));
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

    /// Pause plan scans while stopping, saving a phase change or finishing a turn.
    pub(in crate::session) fn plan_scan_hold(&self) -> Option<plan_execution::ScanDiscard> {
        if self.pending_execution_phase.is_some() {
            Some(plan_execution::ScanDiscard::PhasePending)
        } else if self.collection.is_some() {
            Some(plan_execution::ScanDiscard::Collecting)
        } else if !self.state.is_active() || self.finalization.is_some() {
            Some(plan_execution::ScanDiscard::TurnFinishing)
        } else {
            None
        }
    }

    /// Wait for one source without retaining the session state or presentation lock.
    pub(super) async fn next(&mut self, reporting_failure: bool) -> Result<ExchangeEvent> {
        loop {
            if reporting_failure || self.failure.is_some() {
                // While an editor write is in flight, let its acknowledgment run first.
                // Polling an already closed provider stream here would starve the writer.
                if !self.sending_events
                    && !self.pending_events.is_empty()
                {
                    return Ok(ExchangeEvent::EventsReady);
                }
                tokio::select! {
                    checkpoint = async {
                        match self.checkpoint.as_mut() {
                            Some(task) => task.wait().await,
                            None => std::future::pending().await,
                        }
                    } => return Ok(ExchangeEvent::Checkpoint(checkpoint)),
                    event = self.events.recv(), if self.stream_open && !self.sending_events && self.pending_events.len() < forge_protocol::MAX_PENDING_FRAMES => match event {
                        Ok(Some(event)) => return Ok(ExchangeEvent::ProviderEvent(event)),
                        Ok(None) => { self.stream_open = false; continue; }
                        Err(error) => { self.stream_open = false; return Ok(ExchangeEvent::JobFailed(error.into())); }
                    },
                    ready = self.session_events.notified(), if self.draining_events && !self.sending_events && self.pending_events.len() < forge_protocol::MAX_PENDING_FRAMES => match ready {
                        Ok(()) => return Ok(ExchangeEvent::EventsReady),
                        Err(_) => { self.draining_events = false; self.event_claim = None; continue; }
                    },
                    else => std::future::pending::<()>().await,
                }
                continue;
            }
            if !self.sending_events
                && !self.pending_events.is_empty()
            {
                return Ok(ExchangeEvent::EventsReady);
            }
            if !self.sending_events
                && !self.question_stop_pending
                && self.steering.pending.is_empty()
                && self.state.has_reply()
            {
                // A bounded staging window is not the entire accepted observation prefix.
                // Recheck both queues before exposing a deferred provider result.
                if let Some(event) = self.events.try_next()? {
                    self.pending_events.push_back(event);
                    return Ok(ExchangeEvent::EventsReady);
                }
                if self.session_events.has_pending()? {
                    return Ok(ExchangeEvent::EventsReady);
                }
                return Ok(ExchangeEvent::ProviderReady);
            }
            let cancellation = self.cancellation.clone();
            tokio::select! {
                biased;
                request = self.callbacks.recv(), if self.callback.is_none() && !self.callbacks.is_closed() => {
                    if let Some(request) = request { return Ok(ExchangeEvent::ToolCallback(Box::new(request))); }
                }
                () = self.steering.pending.changed.notified(), if self.state.has_reply() => continue,
                () = cancellation.cancelled(), if self.collection.is_none() => return Ok(ExchangeEvent::Cancelled),
                changed = self.question_changes.changed(), if self.question_enabled => {
                    changed.context("question updates ended during the turn")?;
                    return Ok(ExchangeEvent::QuestionChanged);
                }
                checkpoint = async {
                    match self.checkpoint.as_mut() {
                        Some(task) => task.wait().await,
                        None => std::future::pending().await,
                    }
                } => return Ok(ExchangeEvent::Checkpoint(checkpoint)),
                () = async {
                    if let Some(sent) = &self.steering_sent {
                        sent.notified().await;
                    }
                }, if self.steering_sent.is_some() => {
                    self.steering_sent = None;
                    continue;
                }
                input = self.steering.active.receive(), if self.steering_sent.is_none() && self.steering.deferred.is_empty() && !self.state.has_reply() => {
                    let input = input.context("parent input receiver closed")?;
                    return Ok(ExchangeEvent::UserInput(input));
                }
                plan_tool = async {
                    match self.plan_tool_requests.as_mut() {
                        Some(receiver) => receiver.recv().await,
                        None => std::future::pending().await,
                    }
                } => match plan_tool {
                    Some(request) => return Ok(ExchangeEvent::PlanToolRequest(request)),
                    None => self.plan_tool_requests = None,
                },
                _ = self.scan_interval.tick(), if self.execution_id.is_some() && self.plan_scan_hold().is_none() => return Ok(ExchangeEvent::PlanScan),
                () = todos::read(&mut self.todos), if !self.sending_events => return Ok(ExchangeEvent::TodosRead),
                native = Self::next_provider_event(&mut self.events, &mut self.stream_open, &mut self.state), if self.state.is_active() && !self.sending_events && self.pending_events.len() < forge_protocol::MAX_PENDING_FRAMES => return native,
                ready = self.session_events.notified(), if !self.sending_events && self.pending_events.len() < forge_protocol::MAX_PENDING_FRAMES => { ready?; return Ok(ExchangeEvent::EventsReady); }
                error = updates::failed(self.update_sink.as_ref()) => return Ok(ExchangeEvent::UpdateFailed(error)),
            }
        }
    }

    /// Release the host's reply wait or retry timer before validating cancelled tools.
    pub(in crate::session) async fn abort_prompt_wait(&mut self) -> Result<()> {
        // The provider thread owns the native send. Even when it cannot confirm the
        // result, the host task must drop its settlement ticket before cleanup.
        let mut worker = self.state.take_task();
        worker.abort_all();
        while let Some(result) = worker.join_next().await {
            if let Err(error) = result
                && !error.is_cancelled()
            {
                return Err(error.into());
            }
        }
        Ok(())
    }

    pub(super) fn queue_prompt(
        &mut self,
        command: Option<provider::SteerCommand>,
        retry: RetryState,
    ) {
        self.state = PromptState::Pending { command, retry };
        self.question_enabled = true;
    }

    /// Start the provider task only after the session authorizes the pending input.
    pub(super) fn send(&mut self) {
        if !matches!(self.state, PromptState::Pending { .. }) || self.cancellation.is_requested() {
            return;
        }
        let PromptState::Pending { command, retry } = std::mem::take(&mut self.state) else {
            unreachable!()
        };
        let prompt = self.prompt.clone();
        let engine = self.engine.clone();
        let sink = self.provider_event_sink.clone();
        let submissions = self.submissions.clone();
        let settlement = self.settlement.clone();
        self.state.spawn(async move {
            let steering = command.map(|command| (command, sink.clone()));
            let response = provider::retry::execute_until_ready(
                &engine, prompt, sink, &submissions, settlement, retry,
            );
            match steering {
                Some((command, sink)) => command.complete_with(response, sink).await,
                None => response.await,
            }
        });
    }

    /// Poll the provider stream before its result to preserve native event order.
    pub(super) async fn next_provider_event(
        events: &mut provider::events::HarnessEventStream,
        stream_open: &mut bool,
        state: &mut PromptState,
    ) -> Result<ExchangeEvent> {
        loop {
            tokio::select! {
                biased;
                event = events.recv(), if *stream_open => match event? {
                    Some(event) => return Ok(ExchangeEvent::ProviderEvent(event)),
                    None => *stream_open = false,
                },
                result = state.join() => return result,
            }
        }
    }
}

/// Keep sends pending until the session has applied Stop and other queued commands.
#[derive(Default)]
pub(super) enum PromptState {
    Pending {
        command: Option<provider::SteerCommand>,
        retry: RetryState,
    },
    Sending(tokio::task::JoinSet<Result<ProviderAttempt>>),
    Replied(ProviderAttempt),
    /// A newer provider result invalidated the previous send permit.
    Retry {
        prompt: Box<ProviderPrompt>,
        command: Option<provider::SteerCommand>,
        retry: RetryState,
    },
    #[default]
    Idle,
}

impl PromptState {
    pub(super) fn pending() -> Self {
        Self::Pending { command: None, retry: RetryState::default() }
    }

    pub(super) fn is_active(&self) -> bool {
        matches!(self, Self::Pending { .. } | Self::Sending(_))
    }

    pub(super) fn has_reply(&self) -> bool {
        matches!(self, Self::Replied(_))
    }

    pub(super) fn spawn(
        &mut self,
        work: impl std::future::Future<Output = Result<ProviderAttempt>> + Send + 'static,
    ) {
        let mut task = tokio::task::JoinSet::new();
        task.spawn(work);
        *self = Self::Sending(task);
    }

    /// Keep the joined result until all earlier events and accepted steers have been applied.
    async fn join(&mut self) -> Result<ExchangeEvent> {
        let Self::Sending(task) = self else {
            return std::future::pending().await;
        };
        let result = task.join_next().await;
        *self = Self::Idle;
        let reply = result
            .context("provider task ended without an outcome")?
            .context("provider task failed")??;
        *self = Self::Replied(reply);
        Ok(ExchangeEvent::ProviderReady)
    }

    pub(super) fn take_reply(&mut self) -> Result<ProviderAttempt> {
        let Self::Replied(reply) = std::mem::take(self) else {
            crate::error::bail!("missing provider reply");
        };
        Ok(reply)
    }

    pub(super) fn defer_reply(&mut self, reply: Box<Result<TurnReport, ProviderError>>) {
        *self = Self::Replied(ProviderAttempt::Ready(reply));
    }

    pub(super) fn cancel_unsent(&mut self) {
        if matches!(self, Self::Pending { .. } | Self::Idle) {
            self.defer_reply(Box::new(Err(ProviderError::Cancelled)));
        }
    }

    pub(super) fn take_task(&mut self) -> tokio::task::JoinSet<Result<ProviderAttempt>> {
        match std::mem::take(self) {
            Self::Sending(task) => task,
            _ => tokio::task::JoinSet::new(),
        }
    }
}

impl Session {
    /// Revalidate the question and exchange before resending an input the provider declined.
    pub(super) fn retry_prompt(
        &mut self,
        exchange: &Exchange,
        stream: &mut ProviderStream,
    ) -> Result<ExchangeAction> {
        let finish = stream.finalization.as_mut().context("prompt retry has no result")?;
        if stream.collection.is_some() {
            stream.state = PromptState::Idle;
            finish.resume(Err(ProviderError::Cancelled), None)?;
            return Ok(ExchangeAction::Wait);
        }
        if self.view.questions.snapshot().required_in_exchange(&exchange.id) {
            finish.wait_for_retry_answer();
            stream.question_enabled = true;
            return Ok(ExchangeAction::Wait);
        }
        crate::error::ensure!(
            exchange.state() != ExchangeState::Complete,
            "prompt retry cannot reopen a completed exchange"
        );
        let PromptState::Retry { prompt, command, retry } = std::mem::take(&mut stream.state) else {
            crate::error::bail!("missing input for prompt retry");
        };
        stream.prompt = *prompt;
        stream.queue_prompt(command, retry);
        Ok(ExchangeAction::Wait)
    }

    /// Collect session updates for one operation, then restore the previous sink.
    pub(crate) fn with_update_sink<T>(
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
