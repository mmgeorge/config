/// Explain why a checkpoint barrier did not release native execution.
#[derive(Clone, Copy, Debug, Eq, PartialEq, thiserror::Error)]
pub enum CheckpointGateError {
    #[error("checkpoint baseline was not persisted")]
    Persistence,
    #[error("execution ended before checkpoint admission completed")]
    GateClosed,
    #[error("checkpoint barrier exceeded 25 seconds")]
    TimedOut,
}

/// Share the durable baseline barrier with normalized provider callbacks.
#[derive(Clone)]
pub struct ToolGate {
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
    pub async fn wait(&self) -> std::result::Result<(), CheckpointGateError> {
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

/// Retain and cancel asynchronous baseline acquisition with its exchange.
pub(crate) struct CheckpointTask(
    pub(crate)  tokio::task::JoinHandle<
        std::result::Result<super::CheckpointRecord, super::CheckpointCaptureError>,
    >,
);

impl CheckpointTask {
    /// Join the capture without detaching it when the caller stops waiting.
    pub(in crate::session) async fn wait(&mut self) -> crate::error::Result<super::CheckpointRecord> {
        use crate::error::Context;
        (&mut self.0).await.context("checkpoint worker failed")?.map_err(Into::into)
    }

    pub(in crate::session) async fn finish(mut self) -> crate::error::Result<super::CheckpointRecord> {
        self.wait().await
    }
}

impl Drop for CheckpointTask {
    fn drop(&mut self) {
        self.0.abort();
    }
}
