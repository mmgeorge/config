//! Retain a scoped host-effect commit request independently of native terminal evidence.

use super::{HostEffectBatch, InvocationScope, ProviderError};
use forge_provider_api::control::ToolCallId;
use tokio::sync::{mpsc, oneshot};

/// Submit one already-published callback batch to its foreground exchange owner.
pub(crate) struct LiveHostEffect {
    pub(crate) scope: InvocationScope,
    pub(crate) call_id: ToolCallId,
    pub(crate) batch: HostEffectBatch,
    pub(crate) reply: oneshot::Sender<Result<LiveHostCommit, ProviderError>>,
}

impl LiveHostEffect {
    /// Reject unapplied logical intent while retaining evidence of committed filesystem changes.
    pub(crate) fn reject(self, error: ProviderError) {
        if self.batch.completion.host_file_changes.is_empty() {
            self.batch.reject();
        }
        let _ = self.reply.send(Err(error));
    }
}

/// Acknowledge that the owner committed a callback's logical effects.
///
/// The owner adopts any task revision the commit produced into the invocation's task authority
/// in the commit step itself, so the acknowledgment carries no authority of its own.
pub(crate) enum LiveHostCommit {
    Committed,
    /// A validated plan revision was submitted and approved by the current task policy.
    PlanApproved(u32),
    /// The session state rejected the submission before publishing a revision.
    PlanRejected(String),
}

/// Apply bounded backpressure while the owner commits a callback's logical effects.
#[derive(Clone)]
pub(crate) struct LiveHostEffectSender {
    sender: mpsc::Sender<LiveHostEffect>,
}

impl LiveHostEffectSender {
    /// Create one foreground invocation's host-effect route before native dispatch.
    pub(crate) fn channel() -> (Self, mpsc::Receiver<LiveHostEffect>) {
        let (sender, receiver) = mpsc::channel(32);
        (Self { sender }, receiver)
    }

    /// Await the exact logical commit without waiting for provider acceptance or terminal completion.
    pub(crate) async fn commit(
        &self,
        scope: InvocationScope,
        call_id: ToolCallId,
        batch: HostEffectBatch,
    ) -> Result<LiveHostCommit, ProviderError> {
        let (reply, response) = oneshot::channel();
        if let Err(failed) = self
            .sender
            .send(LiveHostEffect {
                scope,
                call_id,
                batch,
                reply,
            })
            .await
        {
            // Failed transport cannot undo a physical mutation already retained in this batch.
            failed.0.reject(ProviderError::Cancelled);
            return Err(ProviderError::Cancelled);
        }
        response
            .await
            .map_err(|_| ProviderError::MutationUnconfirmed)?
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Retain mutation evidence and its check reservation until the owner records it.
    #[tokio::test]
    async fn lost_live_delivery_preserves_committed_file_change()
    -> Result<(), Box<dyn std::error::Error>> {
        for owner_rejects in [false, true] {
            let directory = tempfile::tempdir()?;
            let path = directory.path().join("changed.rs");
            let scope = InvocationScope::new(
                crate::session::provider::ThreadOwner::root("session"),
                "exchange",
            );
            let call = ToolCallId::new("committed-rename")?;
            let change = crate::session::tools::lsp::HostFileChange {
                reservation: Some(std::sync::Arc::new(
                    crate::session::checks::MutationReservation::acquire(
                        &(directory.path()).join("harness-state"),
                        directory.path(),
                    )?,
                )),
                scope: scope.clone(),
                call_id: call.clone(),
                native_item_id: None,
                changes: forge_provider_api::ProviderChangeSet::from(vec![
                    forge_provider_api::ProviderFileChange {
                        path: path.to_string_lossy().into_owned(),
                        move_path: None,
                        kind: forge_provider_api::ProviderChangeKind::Update,
                        diff: "@@ -1 +1 @@\n-old\n+new\n".into(),
                    },
                ]),
            };
            let slot = super::super::CompletionSlot::default();
            let mut completion = super::super::ProviderCompletion::default();
            completion.host_file_changes.push(change.clone());
            let batch = slot.publish_batch(completion)?;
            let (sender, mut requests) = LiveHostEffectSender::channel();
            if owner_rejects {
                let sent = sender.commit(scope, call, batch);
                tokio::pin!(sent);
                assert!(futures_util::poll!(&mut sent).is_pending());
                requests
                    .recv()
                    .await
                    .ok_or("live request missing")?
                    .reject(ProviderError::Cancelled);
                assert!(sent.await.is_err());
            } else {
                drop(requests);
                assert!(sender.commit(scope, call, batch).await.is_err());
            }
            let preview = slot.preview()?;
            assert!(
                crate::session::checks::CheckReservation::acquire(
                    &(directory.path()).join("harness-state"),
                    directory.path(),
                    crate::session::checks::CheckPurpose::Verify
                )
                .is_err()
            );
            preview.batches[0].completion.host_file_changes[0].recorded()?;
            assert!(
                crate::session::checks::CheckReservation::acquire(
                    &(directory.path()).join("harness-state"),
                    directory.path(),
                    crate::session::checks::CheckPurpose::Verify
                )
                .is_ok()
            );
            assert!(!preview.batches[0].is_rejected());
            assert_eq!(
                preview
                    .completion
                    .ok_or("physical evidence lost")?
                    .host_file_changes,
                vec![change]
            );
        }
        Ok(())
    }
}
