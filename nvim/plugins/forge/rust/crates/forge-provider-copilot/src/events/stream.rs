use crate::failure::{Context, Result};
use copilot_sdk::SessionEvent;
use copilot_sdk::subscription::RecvErrorKind;
use forge_provider_api::lifecycle::ExecutionError;
use forge_provider_runtime::error::now_ms;
use std::time::Instant;

/// A native event with the wall and monotonic clocks read when the SDK delivered it.
///
/// Queue and decoder waits after receipt therefore never count as provider time.
pub(crate) struct ReceivedEvent {
    pub(crate) event: SessionEvent,
    pub(crate) at_ms: i64,
    pub(crate) at: Instant,
}

impl ReceivedEvent {
    /// Read both clocks for an event that has just arrived.
    fn now(event: SessionEvent) -> Self {
        Self {
            event,
            at_ms: now_ms(),
            at: Instant::now(),
        }
    }
}

/// Preserve native order without imposing an adapter-local event-count limit.
enum NativeReceiver {
    Live(tokio::sync::mpsc::UnboundedReceiver<ReceivedEvent>),
    #[cfg(test)]
    Fixture(tokio::sync::mpsc::Receiver<SessionEvent>),
}
impl NativeReceiver {
    /// Drain the retained native queue before observing its producer's failure.
    async fn recv(&mut self) -> Option<ReceivedEvent> {
        match self {
            Self::Live(receiver) => receiver.recv().await,
            #[cfg(test)]
            Self::Fixture(receiver) => receiver.recv().await.map(ReceivedEvent::now),
        }
    }
}

/// Drains SDK notifications without owning the session or blocking on presentation.
pub(crate) struct SessionEventStream {
    receiver: NativeReceiver,
    task: Option<tokio::task::JoinHandle<Result<()>>>,
    session_id: String,
    startup: Option<tokio::sync::oneshot::Sender<bool>>,
}

impl SessionEventStream {
    /// Drain a subscription installed before the native session starts.
    ///
    /// [`Self::finish_startup`] must then report whether the session started.
    pub(crate) fn from_subscription(
        mut subscription: copilot_sdk::subscription::EventSubscription,
        session_id: String,
        harness_session_id: String,
    ) -> Self {
        let (sender, receiver) = tokio::sync::mpsc::unbounded_channel();
        let (startup, started) = tokio::sync::oneshot::channel();
        let stream_session_id = session_id.clone();
        let native_thread_id = session_id.clone();
        let task = tokio::spawn(async move {
            let result: std::result::Result<(), ExecutionError> = async {
                loop {
                    let received = match subscription.recv().await {
                        Ok(event) => ReceivedEvent::now(event),
                        Err(error) => {
                            // The SDK also closes the subscription of a session that failed to start.
                            if matches!(error.kind(), RecvErrorKind::Closed)
                                && started.await == Ok(false)
                            {
                                return Ok(());
                            }
                            let (failure, diagnostic) = match error.kind() {
                                RecvErrorKind::Lagged(_) => (
                                    forge_provider_api::lifecycle::ExecutionError::EventStreamOverflow,
                                    "Copilot event subscription overflowed",
                                ),
                                RecvErrorKind::Closed => (
                                    forge_provider_api::lifecycle::ExecutionError::EventStreamClosed,
                                    "Copilot event subscription closed unexpectedly",
                                ),
                                _ => (
                                    forge_provider_api::lifecycle::ExecutionError::InvalidRequiredEvent,
                                    "Copilot event subscription failed",
                                ),
                            };
                            return Err(failure.with_cause(diagnostic, error));
                        }
                    };
                    tracing::trace!(
                        target: "forge::record",
                        event_name = "provider.notification",
                        provider = "copilot",
                        direction = "incoming",
                        method = %received.event.event_type,
                        session_id = %harness_session_id,
                        thread_id = %native_thread_id,
                    );
                    if sender.send(received).is_err() {
                        return Ok(());
                    }
                }
            }
            .await;
            result.map_err(|failure| forge_provider_api::ProviderError::Execution(failure).into())
        });
        Self {
            receiver: NativeReceiver::Live(receiver),
            task: Some(task),
            session_id: stream_session_id,
            startup: Some(startup),
        }
    }

    #[cfg(test)]
    pub(crate) fn fixture(
        receiver: tokio::sync::mpsc::Receiver<SessionEvent>,
        task: tokio::task::JoinHandle<Result<()>>,
    ) -> Self {
        Self {
            receiver: NativeReceiver::Fixture(receiver),
            task: Some(task),
            session_id: "fixture".into(),
            startup: None,
        }
    }

    /// Report whether the native session started, so its closure is expected only if it did not.
    pub(crate) fn finish_startup(&mut self, started: bool) {
        if let Some(startup) = self.startup.take() {
            let _ = startup.send(started);
        }
    }

    /// Stop and join the SDK subscription reader before releasing its session.
    pub(crate) async fn close(&mut self) -> Result<()> {
        let Some(task) = self.task.as_mut() else {
            return Ok(());
        };
        task.abort();
        let result = task.await;
        self.task.take();
        match result {
            // The producer has already published an event-stream error to the generation.
            // Joining that failed producer proves collection; it is not a second cleanup error.
            Ok(Err(error))
                if matches!(
                    error.provider(),
                    Some(forge_provider_api::ProviderError::Execution(_))
                ) =>
            {
                Ok(())
            }
            Ok(result) => result,
            Err(error) if error.is_cancelled() => Ok(()),
            Err(error) => Err(error).context("Copilot event intake failed during collection"),
        }
    }

    /// Receive retained notifications in SDK order without doing work on the intake task.
    pub(crate) async fn recv(&mut self) -> Result<ReceivedEvent> {
        if let Some(received) = self.receiver.recv().await {
            return Ok(received);
        }
        let result = self
            .task
            .as_mut()
            .context("Copilot event intake was already collected")?
            .await;
        self.task.take();
        result
            .with_context(|| {
                format!(
                    "Copilot session {} intake task did not complete normally",
                    self.session_id
                )
            })?
            .with_context(|| format!("Copilot session {} event intake failed", self.session_id))?;
        crate::failure::bail!(
            "Copilot session {} intake task exited without a subscription error",
            self.session_id
        )
    }
}

impl Drop for SessionEventStream {
    fn drop(&mut self) {
        if let Some(task) = &self.task {
            task.abort();
        }
    }
}
