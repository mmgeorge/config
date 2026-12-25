//! Schedule the server's input after applying any pending commands.

use super::*;

/// Keep handoff evidence separate from request lifecycle and native acceptance.
pub(super) enum PromptSend {
    NotStarted,
    InFlight {
        scope: crate::session::provider::InvocationScope,
        confirmation: crate::session::provider::SendConfirmationReceiver,
    },
    Sent(Arc<forge_provider_api::submission::SendConfirmation>),
    Lost,
}

/// Wait for the provider to confirm a send without holding the session lock.
pub(super) struct PendingSend {
    pub(super) work_id: uuid::Uuid,
    pub(super) confirmation: crate::session::provider::SendConfirmationReceiver,
}

pub(super) struct ScheduledInput {
    pub(super) id: uuid::Uuid,
    /// Moves to a blocking worker during a synchronous session update.
    pub(super) request: Option<InputRequest>,
    pub(super) reply: Option<oneshot::Sender<Result<ExchangeResult>>>,
    pub(super) jobs: ExchangeJobs,
    /// Keep mutation guards alive if history cannot save the result.
    pub(super) unapplied: Vec<ExchangeEvent>,
    pending_callbacks: VecDeque<Box<crate::session::provider::CallbackRequest>>,
    pub(super) stop_events: VecDeque<ExchangeEvent>,
    pub(super) handoff: PromptSend,
    pub(super) provider_permit: crate::session::provider_slot::ProviderPermit,
}

impl ScheduledInput {
    /// Reject queued input before it starts and return the reason to any waiting caller.
    pub(super) fn reject(self, reason: &str, session: &str, step: u64) {
        tracing::debug!(session, step, %self.id, reason, "rejecting queued prompt");
        if let Some(reply) = self.reply {
            let _ = reply.send(Err(crate::error::HarnessError::Rejected(reason.to_owned())));
        }
    }

    pub(super) fn new(
        id: uuid::Uuid,
        request: InputRequest,
        reply: Option<oneshot::Sender<Result<ExchangeResult>>>,
        updates: crate::session::updates::SessionUpdateStream,
        provider_permit: crate::session::provider_slot::ProviderPermit,
    ) -> Self {
        Self {
            id,
            request: Some(request),
            reply,
            jobs: ExchangeJobs::new(updates),
            unapplied: Vec::new(),
            pending_callbacks: VecDeque::new(),
            stop_events: VecDeque::new(),
            handoff: PromptSend::NotStarted,
            provider_permit,
        }
    }

    /// Subscribe once so a cancelled wait can resume without losing the confirmation.
    pub(super) fn pending_handoff(&mut self) -> Option<PendingSend> {
        if matches!(self.handoff, PromptSend::NotStarted)
            && let Some((scope, confirmation)) = self.request.as_ref()?.send_confirmation()
        {
            self.handoff = PromptSend::InFlight { scope, confirmation };
        }
        match &self.handoff {
            PromptSend::InFlight { confirmation, .. } => Some(PendingSend {
                work_id: self.id,
                confirmation: confirmation.clone(),
            }),
            PromptSend::NotStarted | PromptSend::Sent(_) | PromptSend::Lost => None,
        }
    }

    /// Record a send result already available before retiring the native request.
    pub(super) fn read_handoff(&mut self, session: &str, step: u64) {
        if let PromptSend::InFlight { confirmation, .. } = &self.handoff
            && let Some(result) = confirmation.current().transpose()
        {
            self.record_handoff(result, session, step);
        }
    }

    /// Record the native send independently of input acceptance and the provider's reply.
    pub(super) fn record_handoff(
        &mut self,
        result: Result<
            Arc<forge_provider_api::submission::SendConfirmation>,
            forge_provider_api::submission::SendUnconfirmedError,
        >,
        session: &str,
        step: u64,
    ) {
        let PromptSend::InFlight { scope, .. } = &self.handoff else {
            return;
        };
        match result {
            Ok(confirmation) if confirmation.scope() == scope => {
                tracing::debug!(session, step, target = "input", "native send confirmed");
                tracing::info!(event_name = "startup.input", session_id = session,
                    phase = "native_dispatch", exchange_id = %scope.exchange_id,
                    turn_id = %scope.turn_id);
                self.handoff = PromptSend::Sent(confirmation);
            }
            Ok(_) | Err(_) => self.handoff = PromptSend::Lost,
        }
    }

    pub(super) async fn next(&mut self) -> ExchangeWake {
        if let Some(event) = self.stop_events.pop_front() {
            return ExchangeWake::Event(Box::new(event));
        }
        self.jobs.next(self.request.as_mut()).await
    }

    /// Apply events in order. Commands must be able to reject a pending tool invocation first.
    pub(super) async fn update(
        &mut self,
        env: &SessionContext,
        mut event: ExchangeEvent,
        storage_unavailable: bool,
    ) -> Result<ExchangeProgress> {
        if self.jobs.finished() {
            event.send_events(|events| env.services.editor.send_batch(events).map_err(Into::into));
            if let ExchangeEvent::ToolCallback(request) = event {
                request.reject(crate::session::provider::ProviderError::MutationUnconfirmed);
            }
            return self.jobs.schedule(ExchangeAction::Wait);
        }
        if let ExchangeEvent::ToolCallback(request) = event {
            self.pending_callbacks.push_back(request);
            return Ok(ExchangeProgress::Waiting);
        }
        if storage_unavailable {
            self.unapplied.push(event);
            crate::error::bail!("cannot update the exchange after session storage failed");
        }
        event.send_events(|events| env.services.editor.send_batch(events).map_err(Into::into));
        // Most streaming writes need no lock or blocking task.
        if matches!(&event, ExchangeEvent::Streamed(events) if events.is_empty())
            && self.request.as_ref().and_then(InputRequest::running)
                .is_some_and(|stream| stream.failure.is_none() && stream.pending_events.is_empty())
        {
            return self.jobs.schedule(ExchangeAction::Wait);
        }
        let stopping = matches!(event, ExchangeEvent::CollectionStarted(_));
        if stopping {
            self.reject_pending_callbacks();
        }
        let action = self.apply_update(&env.live, event).await?;
        if stopping {
            self.retire_pending_jobs();
        }
        let progress = self.jobs.schedule(action)?;
        if self.jobs.finished() {
            self.request.take();
        }
        Ok(progress)
    }

    /// A session update can write history. Only the blocking worker holds the lock during it.
    async fn apply_update(
        &mut self,
        live: &Arc<Mutex<Session>>,
        event: ExchangeEvent,
    ) -> Result<ExchangeAction> {
        let mut live = live.clone().lock_owned().await;
        let Some(mut request) = self.request.take() else {
            return match event {
                ExchangeEvent::JobFailed(error) => Err(error),
                _ => Err(crate::error::HarnessError::Rejected("session update lost its input".to_owned())),
            };
        };
        let (request, action) = tokio::task::spawn_blocking(move || {
            let action = live.update_input(&mut request, event);
            (request, action)
        }).await.map_err(|error| {
            crate::error::HarnessError::Rejected(format!("session update failed: {error}"))
        })?;
        self.request = Some(request);
        action
    }

    /// Apply one tool request after checking whether a command stopped the input.
    pub(super) async fn apply_pending_callback(
        &mut self,
        live: &Arc<Mutex<Session>>,
        allow_callbacks: bool,
    ) {
        if !allow_callbacks || self.jobs.finished() {
            self.reject_pending_callbacks();
            return;
        }
        if self.request.as_ref().and_then(|request| request.stream.as_ref())
            .is_some_and(|stream| stream.callback.is_some())
        {
            return;
        }
        if let Some(request) = self.pending_callbacks.pop_front() {
            let result = self.apply_update(live, ExchangeEvent::ToolCallback(request)).await
                .and_then(|action| self.jobs.schedule(action));
            if let Err(error) = result {
                self.stop_events.push_back(ExchangeEvent::JobFailed(error));
            }
        }
    }

    pub(super) fn reject_pending_callbacks(&mut self) {
        for request in self.pending_callbacks.drain(..) {
            request.reject(crate::session::provider::ProviderError::Cancelled);
        }
    }

    /// Release deferred steering before waiting for the provider to restart.
    pub(super) fn release_steering(&mut self) {
        if let Some(stream) = self.request.as_mut().and_then(|request| request.stream.as_mut()) {
            stream.steering.discard_unsent();
        }
        self.unapplied.retain_mut(|event| match event {
            ExchangeEvent::UserInput(_) => false,
            ExchangeEvent::SteeringFinished(input, _) => {
                input.take();
                true
            }
            _ => true,
        });
    }

    /// Release discarded refreshes before checking the provider's outstanding tool results.
    pub(super) fn finish_cancelled_tools(&mut self) -> Result<()> {
        self.unapplied.retain(|event| !matches!(event, ExchangeEvent::SettlementReady { .. }));
        self.stop_events.retain(|event| !matches!(event, ExchangeEvent::SettlementReady { .. }));
        match &self.request {
            Some(request) => match &request.stream {
                Some(stream) => stream.finish_cancelled_tools(),
                None => Ok(()),
            },
            None if self.jobs.finished() => Ok(()),
            // A blocking worker lost the request before saving its tool changes.
            None => crate::error::bail!("the session lost its input during cleanup"),
        }
    }

    pub(super) fn start_jobs(&mut self, allow_new: bool) {
        if let Some(request) = &mut self.request {
            if allow_new {
                request.send_prompt();
            } else if request.stop_requested() {
                self.retire_pending_jobs();
            }
        }
        self.jobs.start(allow_new);
    }

    fn retire_pending_jobs(&mut self) {
        for job in std::mem::take(&mut self.jobs.pending) {
            if job.runs_during_stop() {
                self.jobs.pending.push_back(job);
            } else {
                self.stop_events.push_back(job.retire());
            }
        }
    }
}

/// Queue Stop decisions before the scheduled input reads provider events.
///
/// Without an active turn the decisions have no reader, so the source is still drained and the
/// decisions are dropped.
pub(super) fn drain_stop_events(
    mut active: Option<&mut ScheduledInput>,
    mut next: impl FnMut() -> Option<ExchangeEvent>,
) {
    while let Some(signal) = next() {
        if let Some(turn) = active.as_deref_mut() {
            turn.stop_events.push_back(signal);
        }
    }
}
