/// Explain why a checkpoint barrier did not release native execution.
#[derive(Clone, Copy, Debug, Eq, PartialEq, thiserror::Error)]
pub(crate) enum CheckpointGateError {
    #[error("checkpoint baseline was not persisted")]
    Persistence,
    #[error("execution ended before checkpoint admission completed")]
    GateClosed,
    #[error("checkpoint barrier exceeded 25 seconds")]
    TimedOut,
}

/// Share the durable baseline barrier with normalized provider callbacks.
#[derive(Clone)]
pub(crate) struct ToolGate {
    state: tokio::sync::watch::Sender<Option<std::result::Result<(), CheckpointGateError>>>,
}

impl ToolGate {
    /// Create a closed barrier that releases only after durable baseline persistence.
    pub(crate) fn new() -> Self {
        Self {
            state: tokio::sync::watch::channel(None).0,
        }
    }

    /// Publish the first terminal result atomically and ignore late replacement attempts.
    pub(crate) fn complete(&self, result: std::result::Result<(), CheckpointGateError>) {
        self.state.send_if_modified(|state| {
            if state.is_some() {
                return false;
            }
            *state = Some(result);
            true
        });
    }

    /// Report whether baseline persistence released the barrier.
    pub(crate) fn ready(&self) -> bool {
        matches!(self.state.borrow().as_ref(), Some(Ok(())))
    }

    /// Wait for baseline persistence without accepting a later result after failure.
    pub(crate) async fn wait(&self) -> std::result::Result<(), CheckpointGateError> {
        let mut state = self.state.subscribe();
        tokio::time::timeout(std::time::Duration::from_secs(25), async {
            loop {
                if let Some(result) = *state.borrow_and_update() {
                    return result;
                }
                state
                    .changed()
                    .await
                    .map_err(|_| CheckpointGateError::GateClosed)?;
            }
        })
        .await
        .map_err(|_| CheckpointGateError::TimedOut)?
    }
}

/// The opening checkpoint's capture. Dropping it stops the capture.
pub(crate) struct CheckpointTask {
    capture: tokio::task::JoinHandle<()>,
    result: tokio::sync::oneshot::Receiver<CaptureResult>,
    running: tokio::sync::watch::Receiver<()>,
}

type CaptureResult = std::result::Result<super::CheckpointRecord, super::CheckpointCaptureError>;

/// Tells a running turn that the exchange's checkpoint can be saved.
pub(crate) struct CheckpointReady(tokio::sync::watch::Receiver<()>);

impl CheckpointTask {
    pub(in crate::session) fn spawn(
        capture: impl Future<Output = CaptureResult> + Send + 'static,
    ) -> Self {
        let (sender, result) = tokio::sync::oneshot::channel();
        let (finished, running) = tokio::sync::watch::channel(());
        let capture = tokio::spawn(async move {
            // Dropped after the result is sent, even if the capture panics.
            let _finished = finished;
            let _ = sender.send(capture.await);
        });
        Self {
            capture,
            result,
            running,
        }
    }

    pub(in crate::session) fn ready(&self) -> CheckpointReady {
        CheckpointReady(self.running.clone())
    }

    /// Read the result after [`CheckpointReady`] reported it.
    pub(in crate::session) fn result(mut self) -> crate::error::Result<super::CheckpointRecord> {
        use crate::error::Context;
        self.result
            .try_recv()
            .context("checkpoint worker failed")?
            .map_err(Into::into)
    }

    pub(in crate::session) async fn finish(
        mut self,
    ) -> crate::error::Result<super::CheckpointRecord> {
        use crate::error::Context;
        (&mut self.result)
            .await
            .context("checkpoint worker failed")?
            .map_err(Into::into)
    }

    pub(in crate::session) fn abort(&self) {
        self.capture.abort();
    }

    /// Wait until the capture has ended. An aborted capture is not a failure.
    pub(in crate::session) async fn join(
        &mut self,
    ) -> std::result::Result<(), super::CheckpointCaptureError> {
        match (&mut self.capture).await {
            Ok(()) => self
                .result
                .try_recv()
                .map_or(Ok(()), |result| result.map(drop)),
            Err(error) if error.is_cancelled() => Ok(()),
            Err(source) => Err(super::CheckpointCaptureError::WorkerJoin { source }),
        }
    }
}

impl CheckpointReady {
    pub(in crate::session) async fn wait(&mut self) {
        // The capture only closes this channel. It never sends a value.
        while self.0.changed().await.is_ok() {}
    }
}

impl Drop for CheckpointTask {
    fn drop(&mut self) {
        self.capture.abort();
    }
}
