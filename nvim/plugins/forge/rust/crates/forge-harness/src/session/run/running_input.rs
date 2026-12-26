//! Hold the queued and running input, and apply events to the running one.

use super::*;
use crate::session::SendStage;
use crate::session::exchange::{StopUpdate, WaitingChange};
use crate::session::services::StopResources;

/// The provider's answer about whether it received the prompt.
pub(super) struct PromptSend {
    scope: crate::session::provider::InvocationScope,
    pub(super) confirmation: crate::session::provider::SendConfirmationReceiver,
    /// The loop already told the waiting command.
    reported: bool,
}

/// The next turn, waiting to start with its provider permit.
pub(super) struct QueuedInput {
    pub(super) id: uuid::Uuid,
    pub(super) request: InputRequest,
    pub(super) reply: Option<oneshot::Sender<Result<ExchangeResult>>>,
    pub(super) updates: crate::session::updates::SessionUpdateStream,
    pub(super) provider_permit: crate::session::provider_slot::ProviderPermit,
}

impl QueuedInput {
    /// Refuse the input and return the reason to any waiting caller.
    pub(super) fn reject(self, reason: &str, session: &str, step: u64) {
        tracing::debug!(session, step, %self.id, reason, "rejecting queued prompt");
        if let Some(reply) = self.reply {
            let _ = reply.send(Err(crate::error::HarnessError::Rejected(reason.to_owned())));
        }
    }

    /// Create the running input whose first job opens the turn.
    pub(super) fn start(self, resources: StopResources) -> RunningInput {
        RunningInput {
            id: self.id,
            request: Some(self.request),
            reply: self.reply,
            jobs: ExchangeJobs::new(self.updates, Some(resources)),
            waiting_change: None,
            unapplied: Vec::new(),
            pending_callbacks: VecDeque::new(),
            stop_events: VecDeque::new(),
            prompt: None,
            provider_permit: self.provider_permit,
        }
    }
}

pub(super) struct RunningInput {
    pub(super) id: uuid::Uuid,
    /// Moves to a blocking worker during a synchronous session update.
    pub(super) request: Option<InputRequest>,
    pub(super) reply: Option<oneshot::Sender<Result<ExchangeResult>>>,
    pub(super) jobs: ExchangeJobs,
    /// A job's change that needs a later event before it applies.
    pub(super) waiting_change: Option<WaitingChange>,
    /// Keep mutation guards alive if history cannot save the result.
    pub(super) unapplied: Vec<ExchangeEvent>,
    pending_callbacks: VecDeque<Box<crate::session::provider::CallbackRequest>>,
    pub(super) stop_events: VecDeque<ExchangeEvent>,
    /// Absent until the turn can send its prompt.
    prompt: Option<PromptSend>,
    pub(super) provider_permit: crate::session::provider_slot::ProviderPermit,
}

impl RunningInput {
    /// Get the send whose result the loop has not reported yet.
    pub(super) fn unreported_send(&mut self) -> Option<&mut PromptSend> {
        if self.prompt.is_none() {
            let (scope, confirmation) = self.request.as_ref()?.send_confirmation()?;
            self.prompt = Some(PromptSend {
                scope,
                confirmation,
                reported: false,
            });
        }
        self.prompt.as_mut().filter(|prompt| !prompt.reported)
    }

    pub(super) fn mark_send_reported(&mut self) {
        if let Some(prompt) = &mut self.prompt {
            prompt.reported = true;
        }
    }

    pub(super) fn prompt_started(&self) -> bool {
        self.prompt.is_some()
    }

    /// Read the send result. It is separate from the provider accepting or answering the input.
    pub(super) fn send_result(
        &self,
    ) -> Option<
        Result<
            Arc<forge_provider_api::submission::SendConfirmation>,
            forge_provider_api::submission::SendUnconfirmedError,
        >,
    > {
        let prompt = self.prompt.as_ref()?;
        let result = prompt.confirmation.current().transpose()?;
        Some(result.and_then(|confirmation| {
            if confirmation.scope() == &prompt.scope {
                Ok(confirmation)
            } else {
                Err(forge_provider_api::submission::SendUnconfirmedError)
            }
        }))
    }

    pub(super) fn send_stage(
        &self,
        timeline: &Arc<std::sync::Mutex<crate::session::timeline::SessionTimeline>>,
    ) -> SendStage {
        if matches!(self.send_result(), Some(Err(_))) {
            return SendStage::Lost;
        }
        self.request
            .as_ref()
            .map_or(SendStage::Settled, |request| request.send_stage(timeline))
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
            self.keep_unapplied(event);
            crate::error::bail!("cannot update the exchange after session storage failed");
        }
        event.send_events(|events| env.services.editor.send_batch(events).map_err(Into::into));
        // Most streaming writes need no lock or blocking task.
        if matches!(&event, ExchangeEvent::Streamed(events) if events.is_empty())
            && self
                .request
                .as_ref()
                .and_then(InputRequest::running)
                .is_some_and(|running| {
                    !running.turn.failing() && !running.turn.events.has_pending()
                })
        {
            return self.jobs.schedule(ExchangeAction::Wait);
        }
        let stopping = matches!(event, ExchangeEvent::Stop(StopUpdate::Started(_)));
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
                _ => Err(crate::error::HarnessError::Rejected(
                    "session update lost its input".to_owned(),
                )),
            };
        };
        let mut waiting = self.waiting_change.take();
        let (request, waiting, action) = tokio::task::spawn_blocking(move || {
            let action = live.update_input(&mut request, &mut waiting, event);
            (request, waiting, action)
        })
        .await
        .map_err(|error| {
            crate::error::HarnessError::Rejected(format!("session update failed: {error}"))
        })?;
        self.request = Some(request);
        self.waiting_change = waiting;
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
        if self
            .request
            .as_ref()
            .and_then(InputRequest::running)
            .is_some_and(|running| running.tools.is_busy())
        {
            return;
        }
        if let Some(request) = self.pending_callbacks.pop_front() {
            let result = self
                .apply_update(live, ExchangeEvent::ToolCallback(request))
                .await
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

    /// Keep an event's resources for cleanup. A job's change is refused so the job can finish.
    pub(super) fn keep_unapplied(&mut self, event: ExchangeEvent) {
        if !event.answers_job() {
            self.unapplied.push(event);
        }
    }

    /// Release deferred steering before waiting for the provider to restart.
    pub(super) fn release_steering(&mut self) {
        if let Some(running) = self.request.as_mut().and_then(InputRequest::running_mut) {
            running.turn.discard_unsent_steering();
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

    /// Verify the provider's outstanding tool results after a cancelled turn.
    pub(super) fn finish_cancelled_tools(&mut self) -> Result<()> {
        match &self.request {
            Some(request) => match request.running() {
                Some(running) => running.turn.finish_cancelled_tools(),
                None => Ok(()),
            },
            None if self.jobs.finished() => Ok(()),
            // A blocking worker lost the request before saving its tool changes.
            None => crate::error::bail!("the session lost its input during cleanup"),
        }
    }

    /// Continue the turn's work, or hold an opening while a command needs the session.
    pub(super) fn start_jobs(&mut self, allow_new: bool) {
        // Finishing a turn must continue. The command could be waiting for that turn to end.
        self.jobs.accepts_changes = allow_new
            || self
                .request
                .as_ref()
                .is_none_or(|request| request.running().is_some());
        if !allow_new || self.input_ended() {
            self.start_cleanup_jobs();
        }
        if allow_new {
            if let Some(request) = &mut self.request {
                request.send_prompt();
            }
            self.jobs.start(true);
        }
    }

    /// Start only the jobs that finish work after an input ends.
    pub(super) fn start_cleanup_jobs(&mut self) {
        if self.input_ended() {
            // Refusing a change needs the loop to receive it first.
            self.jobs.accepts_changes = true;
            self.retire_pending_jobs();
        }
        self.jobs.start(false);
    }

    fn input_ended(&self) -> bool {
        self.request.as_ref().is_some_and(InputRequest::ended)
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

/// Queue Stop decisions before the input reads provider events.
///
/// Without an active turn the decisions have no reader, so the source is still drained and the
/// decisions are dropped.
pub(super) fn queue_stop_events(
    mut active: Option<&mut RunningInput>,
    mut next: impl FnMut() -> Option<ExchangeEvent>,
) {
    while let Some(signal) = next() {
        if let Some(turn) = active.as_deref_mut() {
            turn.stop_events.push_back(signal);
        }
    }
}
