//! Keep a provider request and its result alive across iterations of the session loop.

use super::*;
use crate::session::provider::{events::HarnessEventStream, tool_admission::ToolAdmission};
use tokio::task::JoinSet;

pub(in crate::session) struct ProviderCall {
    pub(in crate::session) events: HarnessEventStream,
    pub(super) stream_open: bool,
    pub(in crate::session) cancellation: Arc<TurnCancellationSignal>,
    pub(super) tool_admission: Arc<ToolAdmission>,
    state: CallState,
}

#[derive(Default)]
enum CallState {
    #[default]
    Idle,
    Waiting(Box<ProviderSubmission>),
    Running(JoinSet<Result<ProviderAttempt>>),
    // Stop can run between joining the provider and applying its reply.
    Replied(ProviderAttempt),
}

impl ProviderCall {
    pub(super) fn new(
        events: HarnessEventStream,
        submission: ProviderSubmission,
        cancellation: Arc<TurnCancellationSignal>,
        tool_admission: Arc<ToolAdmission>,
    ) -> Self {
        Self {
            events,
            stream_open: true,
            cancellation,
            tool_admission,
            state: CallState::Waiting(Box::new(submission)),
        }
    }

    pub(super) fn is_active(&self) -> bool {
        matches!(self.state, CallState::Waiting(_) | CallState::Running(_))
    }

    pub(super) fn has_reply(&self) -> bool {
        matches!(self.state, CallState::Replied(_))
    }

    pub(super) fn queue(&mut self, submission: ProviderSubmission) -> Result<()> {
        crate::error::ensure!(matches!(self.state, CallState::Idle), "provider call is still active");
        self.state = CallState::Waiting(Box::new(submission));
        Ok(())
    }

    /// Start a queued send after the session has applied all pending commands.
    pub(super) fn start(&mut self) {
        if !matches!(self.state, CallState::Waiting(_)) {
            return;
        }
        if let CallState::Waiting(submission) = std::mem::take(&mut self.state)
            && !self.cancellation.is_requested()
        {
            self.spawn(submission.run());
        }
    }

    /// Keep the task abortable until cleanup takes it or the session receives its result.
    pub(super) fn spawn(
        &mut self,
        work: impl std::future::Future<Output = Result<ProviderAttempt>> + Send + 'static,
    ) {
        debug_assert!(matches!(self.state, CallState::Idle));
        let mut task = JoinSet::new();
        task.spawn(work);
        self.state = CallState::Running(task);
    }

    /// Drain earlier events before waking the session to apply the reply.
    pub(super) async fn next(&mut self) -> Result<ForegroundSignal> {
        loop {
            tokio::select! {
                biased;
                event = self.events.recv(), if self.stream_open => match event? {
                    Some(event) => return Ok(ForegroundSignal::ProviderEvent(event)),
                    None => self.stream_open = false,
                },
                result = self.state.join() => {
                    result?;
                    return Ok(ForegroundSignal::ProviderReady);
                }
            }
        }
    }

    pub(super) fn take_reply(&mut self) -> Result<ProviderAttempt> {
        let CallState::Replied(reply) = std::mem::take(&mut self.state) else {
            crate::error::bail!("missing provider reply");
        };
        Ok(reply)
    }

    pub(super) fn defer_reply(&mut self, reply: Box<Result<TurnReport, ProviderError>>) {
        self.state = CallState::Replied(ProviderAttempt::Ready(reply));
    }

    /// An unsent request has no provider result to wait for.
    pub(super) fn cancel_unsent(&mut self) {
        if matches!(self.state, CallState::Waiting(_) | CallState::Idle) {
            self.defer_reply(Box::new(Err(ProviderError::Cancelled)));
        }
    }

    pub(super) fn take_task(&mut self) -> JoinSet<Result<ProviderAttempt>> {
        match std::mem::take(&mut self.state) {
            CallState::Running(task) => task,
            _ => JoinSet::new(),
        }
    }
}

impl CallState {
    async fn join(&mut self) -> Result<()> {
        let Self::Running(task) = self else {
            return std::future::pending().await;
        };
        let result = task.join_next().await;
        *self = Self::Idle;
        let reply = result
            .context("provider task ended without an outcome")?
            .context("provider task failed")??;
        *self = Self::Replied(reply);
        Ok(())
    }
}

pub(super) struct ProviderSubmission {
    pub(super) request: ProviderRequest,
    pub(super) engine: Arc<crate::session::provider::threads::ThreadHandle>,
    pub(super) sink: crate::session::provider::HarnessEventSink,
    pub(super) store: Arc<crate::session::provider::submission::SubmissionStore>,
    pub(super) continuation: Option<crate::session::provider::SteerCommand>,
    pub(super) settlement: Arc<crate::session::provider::threads::SettlementCell>,
    pub(super) retry: crate::session::provider::retry::RetryState,
}

impl ProviderSubmission {
    async fn run(self) -> Result<ProviderAttempt> {
        let steering = self.continuation.map(|command| (command, self.sink.clone()));
        let response = crate::session::provider::retry::execute_until_ready(
            self.engine.as_ref(),
            self.request,
            self.sink,
            &self.store,
            self.settlement,
            self.retry,
        );
        match steering {
            Some((command, sink)) => command.complete_with(response, sink).await,
            None => response.await,
        }
    }
}
