//! One provider call: send its prompt, retry or steer it, and collect its result.

mod events;
mod steering;

use super::*;
use crate::session::provider::threads::{SettlementCell, ThreadHandle};
pub(crate) use events::TurnEvents;
pub(crate) use steering::{SteeringGuard, TurnSteering};

/// A stop that reached the input while it was opening or running its turn.
pub(crate) struct RequestedStop {
    pub(super) reason: StopReason,
    pub(super) status: StopStatus,
}

#[derive(Clone, Copy, Eq, PartialEq)]
pub(super) enum StopStatus {
    Pending,
    Confirmed,
    Failed,
}

impl RequestedStop {
    pub(super) fn record(
        stop: &mut Option<Self>,
        reason: StopReason,
        status: StopStatus,
    ) -> Result<()> {
        if let Some(stop) = stop {
            crate::error::ensure!(stop.reason == reason, "turn stop reason changed");
        }
        *stop = Some(Self { reason, status });
        Ok(())
    }

    /// Keep a confirmed stop even if later cleanup fails.
    pub(super) fn fail(stop: &mut Option<Self>) {
        if let Some(stop) = stop
            && stop.status == StopStatus::Pending
        {
            stop.status = StopStatus::Failed;
        }
    }
}

/// A provider call from its first send until the session acknowledges its result.
pub(crate) struct Turn {
    scope: provider::InvocationScope,
    thread: Arc<ThreadHandle>,
    prompt: ProviderPrompt,
    submissions: Arc<provider::submission::SubmissionStore>,
    /// Holds the provider's result until the session acknowledges it.
    settlement: Arc<SettlementCell>,
    cancellation: Arc<TurnCancellationSignal>,
    state: PromptState,
    stop: Option<RequestedStop>,
    /// The input failed. Read the last events, but accept nothing new.
    failing: bool,
    event_sink: HarnessEventSink,
    steering: TurnSteering,
    pub(crate) events: TurnEvents,
}

impl Turn {
    #[allow(clippy::too_many_arguments)]
    pub(super) fn new(
        scope: provider::InvocationScope,
        thread: Arc<ThreadHandle>,
        prompt: ProviderPrompt,
        submissions: Arc<provider::submission::SubmissionStore>,
        cancellation: Arc<TurnCancellationSignal>,
        event_sink: HarnessEventSink,
        steering: provider::ActiveSteering,
        events: TurnEvents,
    ) -> Self {
        Self {
            scope,
            thread,
            prompt,
            submissions,
            settlement: Arc::default(),
            cancellation,
            state: PromptState::pending(),
            stop: None,
            failing: false,
            event_sink,
            steering: TurnSteering::new(steering),
            events,
        }
    }

    pub(crate) fn scope(&self) -> &provider::InvocationScope {
        &self.scope
    }

    /// Prefer the exact native invocation, including a retry started since the last event.
    pub(super) fn invocation_scope(&self) -> Result<provider::InvocationScope, ProviderError> {
        let scope = self
            .thread
            .active_invocation_scope()?
            .unwrap_or_else(|| self.scope.clone());
        if scope.thread_id() != self.scope.thread_id()
            || scope.exchange_id != self.scope.exchange_id
        {
            return Err(ProviderError::from(
                forge_provider_api::ProviderOperationError::new(
                    forge_provider_api::ProviderOperation::TurnInterrupt,
                    forge_provider_api::ProviderErrorKind::WrongInvocation,
                ),
            ));
        }
        Ok(scope)
    }

    pub(crate) fn thread(&self) -> &Arc<ThreadHandle> {
        &self.thread
    }

    pub(crate) fn prompt(&self) -> &provider::ProviderRequest {
        &self.prompt.request
    }

    pub(crate) fn settlement(&self) -> &Arc<SettlementCell> {
        &self.settlement
    }

    /// Send the prompt, once the session has applied Stop and every queued command.
    pub(super) fn send(&mut self) {
        if self.stop.is_some()
            || self.failing
            || self.cancellation.is_requested()
            || !matches!(self.state, PromptState::Pending { .. })
        {
            return;
        }
        let PromptState::Pending { command, retry } = std::mem::take(&mut self.state) else {
            unreachable!()
        };
        let prompt = self.prompt.clone();
        let thread = self.thread.clone();
        let sink = self.event_sink.clone();
        let submissions = self.submissions.clone();
        let settlement = self.settlement.clone();
        self.state.spawn(async move {
            let steering = command.map(|command| (command, sink.clone()));
            let response = provider::retry::execute_until_ready(
                &thread,
                prompt,
                sink,
                &submissions,
                settlement,
                retry,
            );
            match steering {
                Some((command, sink)) => command.complete_with(response, sink).await,
                None => response.await,
            }
        });
    }

    /// Get an event that is already waiting, or the reply once every earlier event was applied.
    pub(super) fn waiting_event(&mut self) -> Result<Option<ExchangeEvent>> {
        if self.events.sending() {
            return Ok(None);
        }
        if self.events.has_pending() {
            return Ok(Some(ExchangeEvent::EventsReady));
        }
        if !self.steering.is_settled() || !self.state.has_reply() {
            return Ok(None);
        }
        Ok(Some(if self.events.receive_waiting()? {
            ExchangeEvent::EventsReady
        } else {
            ExchangeEvent::ProviderReady
        }))
    }

    /// Wait for the next event, steering input or reply without holding the session lock.
    pub(super) async fn next(&mut self) -> Result<ExchangeEvent> {
        loop {
            if let Some(event) = self.waiting_event()? {
                return Ok(event);
            }
            let replied = self.state.has_reply();
            tokio::select! {
                biased;
                input = self.steering.next(replied) => match input? {
                    Some(input) => return Ok(ExchangeEvent::UserInput(input)),
                    None => continue,
                },
                event = self.events.next(&mut self.state, replied) => return event,
            }
        }
    }

    /// Wait for the last events of a failed turn.
    pub(super) async fn next_remaining(&mut self) -> Result<ExchangeEvent> {
        self.events.next_remaining().await
    }

    pub(in crate::session) fn drain_events(&mut self) -> Result<()> {
        self.events.drain(self.failing)
    }

    /// Check whether the session applied the provider's reply and is finishing the turn.
    pub(crate) fn answered(&self) -> bool {
        !self.failing && matches!(self.state, PromptState::Idle | PromptState::Retry { .. })
    }

    /// Check whether the prompt still waits for its send or its reply.
    pub(crate) fn is_active(&self) -> bool {
        self.state.is_active()
    }

    pub(crate) fn failing(&self) -> bool {
        self.failing
    }

    /// Get the signal that only the user's Stop raises for this turn.
    pub(super) fn user_stop(&self) -> &Arc<TurnCancellationSignal> {
        &self.cancellation
    }

    /// Check whether the invocation still owns live updates for this turn.
    pub(in crate::session) fn is_live(&self, scope: &provider::InvocationScope) -> bool {
        scope == self.scope()
            && !self.stopping()
            && !self.failing()
            && !self.answered()
            && !self.cancellation.is_requested()
    }

    pub(super) fn take_reply(&mut self) -> Result<ProviderAttempt> {
        self.state.take_reply()
    }

    pub(super) fn defer_reply(&mut self, reply: Box<Result<TurnReport, ProviderError>>) {
        self.state.defer_reply(reply);
    }

    /// Check whether every event and steer that arrived before the reply was applied.
    pub(super) fn is_settled(&self) -> bool {
        self.steering.is_settled() && self.events.is_settled()
    }

    /// Keep a prompt that lost its send permit to a newer result of the preceding turn.
    pub(super) fn hold_for_retry(
        &mut self,
        prompt: Box<ProviderPrompt>,
        command: Option<provider::SteerCommand>,
        retry: RetryState,
    ) {
        self.state = PromptState::Retry {
            prompt,
            command,
            retry,
        };
    }

    pub(super) fn resend(&mut self) -> Result<()> {
        let PromptState::Retry {
            prompt,
            command,
            retry,
        } = std::mem::take(&mut self.state)
        else {
            crate::error::bail!("missing input for prompt retry");
        };
        self.prompt = *prompt;
        self.state = PromptState::Pending { command, retry };
        Ok(())
    }

    pub(super) fn discard_retry(&mut self) {
        self.state = PromptState::Idle;
    }

    /// Track the turn a provider started after this one without a new prompt.
    pub(super) fn follow(&mut self, scope: &provider::InvocationScope) -> Result<()> {
        self.prompt.request.pending_message_ids = self
            .thread
            .admitted_inputs(&self.scope, scope)?
            .context("the session did not reserve the follow-up turn")?;
        self.scope = scope.clone();
        Ok(())
    }

    pub(super) fn stop(&self) -> Option<&RequestedStop> {
        self.stop.as_ref()
    }

    pub(crate) fn stopping(&self) -> bool {
        self.stop.is_some()
    }

    /// Check whether a command stopped the turn but keeps the exchange.
    pub(super) fn pausing(&self) -> bool {
        self.stop
            .as_ref()
            .is_some_and(|stop| stop.reason == StopReason::Pause)
    }

    pub(super) fn cancelling(&self) -> bool {
        self.stop
            .as_ref()
            .is_some_and(|stop| stop.reason == StopReason::Cancel)
    }

    pub(super) fn record_stop(&mut self, reason: StopReason, status: StopStatus) -> Result<()> {
        RequestedStop::record(&mut self.stop, reason, status)
    }

    pub(super) fn stop_failed(&mut self) {
        RequestedStop::fail(&mut self.stop);
    }

    /// End a prompt that was never sent, so a stop does not wait for its reply.
    pub(super) fn cancel_unsent(&mut self) {
        self.state.cancel_unsent();
    }

    /// Refuse new work and hand over the send the provider is still answering.
    pub(super) fn fail(&mut self) -> tokio::task::JoinSet<Result<ProviderAttempt>> {
        self.failing = true;
        // Restart waits for every input to end. Refuse pending steering now so an
        // unread request cannot wait for the same failed turn to restart.
        self.steering.close();
        self.cancellation.stop_work();
        self.state.take_task()
    }

    /// Release the host's reply wait or retry timer before validating cancelled tools.
    pub(in crate::session) async fn abort_send(&mut self) -> Result<()> {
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

    /// Verify saved tool changes and release the provider reply even when validation fails.
    pub(in crate::session) fn finish_cancelled_tools(&self) -> Result<()> {
        let saved = self
            .settlement
            .seal_mutations(&[])
            .and_then(|()| self.settlement.validate_mutations());
        let released = self
            .settlement
            .checkout()
            .map(|mut checkout| drop(checkout.take()));
        crate::HarnessError::collect_failures([
            saved.context("a tool change could not be confirmed"),
            released.context("release the cancelled provider reply"),
        ])
    }

    /// Get the answers this prompt delivered to the model.
    pub(super) fn question_replies(&self) -> &[forge_provider_api::QuestionReply] {
        use forge_provider_api::forge::TurnKind;
        match self.prompt.request.input.turn().kind() {
            TurnKind::QuestionResponse { response } => std::slice::from_ref(response),
            TurnKind::QuestionBatch { responses } => responses.as_slice(),
            _ => &[],
        }
    }
}

/// Keep sends pending until the session has applied Stop and other queued commands.
#[derive(Default)]
enum PromptState {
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
    fn pending() -> Self {
        Self::Pending {
            command: None,
            retry: RetryState::default(),
        }
    }

    fn is_active(&self) -> bool {
        matches!(self, Self::Pending { .. } | Self::Sending(_))
    }

    fn has_reply(&self) -> bool {
        matches!(self, Self::Replied(_))
    }

    fn spawn(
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

    fn take_reply(&mut self) -> Result<ProviderAttempt> {
        let Self::Replied(reply) = std::mem::take(self) else {
            crate::error::bail!("missing provider reply");
        };
        Ok(reply)
    }

    fn defer_reply(&mut self, reply: Box<Result<TurnReport, ProviderError>>) {
        *self = Self::Replied(ProviderAttempt::Ready(reply));
    }

    fn cancel_unsent(&mut self) {
        if matches!(self, Self::Pending { .. } | Self::Idle) {
            self.defer_reply(Box::new(Err(ProviderError::Cancelled)));
        }
    }

    fn take_task(&mut self) -> tokio::task::JoinSet<Result<ProviderAttempt>> {
        match std::mem::take(self) {
            Self::Sending(task) => task,
            _ => tokio::task::JoinSet::new(),
        }
    }
}
