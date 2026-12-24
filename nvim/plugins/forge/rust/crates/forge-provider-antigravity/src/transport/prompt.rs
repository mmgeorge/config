//! Track native prompt publication, reply handoffs, and interruption.

use super::{AcpConnection, AcpConnectionError, response};
use forge_provider_runtime::error::LockUnpoisoned;
use std::sync::Arc;
use tokio::sync::{oneshot, watch};

/// Order native prompt publication, replies, and cancellation for one invocation.
#[derive(Clone, Default)]
pub(crate) struct PromptCancellation {
    pub(crate) token: tokio_util::sync::CancellationToken,
    replies_drained: tokio_util::sync::CancellationToken,
    state: Arc<std::sync::Mutex<PromptPublication>>,
}

/// Set once one published prompt request's reply has arrived.
pub(super) type ReplyFlag = Arc<watch::Sender<bool>>;

#[derive(Default)]
struct PromptPublication {
    pending_count: usize,
    sealed: bool,
    notified: bool,
    /// The newest published request, whose reply is the handoff signal for a steer behind it.
    newest: Option<ReplyFlag>,
}

/// A prompt request handed to the native driver whose reply is still outstanding.
///
/// Antigravity hands a running turn to a steer by replying to the request the steer interrupts.
/// The handoff signal reports that reply, and the published request's own reply still reports the
/// turn's end.
pub(crate) struct PublishedPrompt {
    pub(super) receiver: oneshot::Receiver<Result<response::NativePromptEnd, AcpConnectionError>>,
    pub(super) method: String,
    pub(super) replied: ReplyFlag,
    pub(super) handoff: Option<watch::Receiver<bool>>,
}

impl PublishedPrompt {
    /// Take the signal that the request this one interrupted has replied.
    ///
    /// It is absent when no earlier request of the invocation was still open, which means the
    /// agent saw its turn end before it read this request.
    pub(crate) fn take_handoff(&mut self) -> Option<watch::Receiver<bool>> {
        self.handoff.take()
    }
}

impl PromptCancellation {
    /// Fence future sends while leaving admitted requests alive until their replies arrive.
    pub(crate) fn seal(&self) {
        let mut state = self.state.lock_unpoisoned();
        state.sealed = true;
        if state.pending_count == 0 {
            self.replies_drained.cancel();
        }
    }

    /// Prevent any further native prompt publication for this invocation.
    pub(crate) fn stop(&self) {
        let mut state = self.state.lock_unpoisoned();
        state.sealed = true;
        self.token.cancel();
        if state.pending_count == 0 {
            self.replies_drained.cancel();
        }
    }

    /// Wait for the last native reply to close prompt publication.
    pub(crate) async fn wait_for_replies(&self) {
        self.replies_drained.cancelled().await;
    }

    /// Send the native notification once even when multiple requests are awaiting replies.
    pub(crate) fn notify(
        &self,
        connection: &AcpConnection,
        session_id: &str,
    ) -> Result<(), AcpConnectionError> {
        let mut state = self.state.lock_unpoisoned();
        state.sealed = true;
        self.token.cancel();
        if state.pending_count == 0 {
            self.replies_drained.cancel();
            return Ok(());
        }
        if state.notified {
            return Ok(());
        }
        connection.cancel(session_id)?;
        state.notified = true;
        Ok(())
    }

    /// Publish while the invocation still owns native work, or when publishing its first prompt.
    ///
    /// Also reports the reply signal of the newest request still awaiting its reply, which is
    /// the one the agent answers when it hands its turn to this request.
    #[allow(clippy::type_complexity)]
    pub(super) fn publish<Sent>(
        &self,
        replied: &ReplyFlag,
        send: impl FnOnce() -> Result<Sent, agent_client_protocol::Error>,
    ) -> Result<Option<(Sent, Option<watch::Receiver<bool>>)>, agent_client_protocol::Error> {
        let mut state = self.state.lock_unpoisoned();
        if state.sealed {
            return Ok(None);
        }
        let handoff = state
            .newest
            .as_ref()
            .filter(|newest| !*newest.borrow())
            .map(|newest| newest.subscribe());
        // Hold the gate through SDK publication so the ordered callback and cancel
        // cannot observe a request that was enqueued but has yet to be counted.
        let sent = send()?;
        state.pending_count += 1;
        state.newest = Some(replied.clone());
        Ok(Some((sent, handoff)))
    }

    /// Enqueue a native setter only while the invocation remains open to publication.
    pub(super) fn publish_configuration<Sent>(&self, send: impl FnOnce() -> Sent) -> Option<Sent> {
        let state = self.state.lock_unpoisoned();
        (!state.sealed).then(send)
    }

    /// Retire one published request as its ordered reply arrives or its response channel closes.
    ///
    /// The request's reply flag is set under the publication gate, so a steer either sees the
    /// request as open when it publishes or sees that it already replied.
    pub(super) fn reply_finished(&self, replied: Option<&ReplyFlag>) {
        let mut state = self.state.lock_unpoisoned();
        if let Some(replied) = replied {
            replied.send_replace(true);
        }
        state.pending_count = state
            .pending_count
            .checked_sub(1)
            .expect("a reply retires its published request once");
        if state.pending_count == 0 {
            state.sealed = true;
            self.replies_drained.cancel();
        }
    }
}

