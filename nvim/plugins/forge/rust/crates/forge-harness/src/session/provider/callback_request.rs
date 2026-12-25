//! Apply a tool update before replying to the provider.

use super::{TurnUpdate, InvocationScope, ProviderError};
use forge_provider_api::host_tools::ToolCallId;
use tokio::sync::{mpsc, oneshot};

/// Ask the session to apply a tool update.
pub(crate) struct CallbackRequest {
    pub(crate) scope: InvocationScope,
    pub(crate) call_id: ToolCallId,
    pub(crate) batch: TurnUpdate,
    pub(crate) reply: oneshot::Sender<Result<CallbackReply, ProviderError>>,
}

impl CallbackRequest {
    /// Reject unapplied logical intent while retaining evidence of committed filesystem changes.
    pub(crate) fn reject(self, error: ProviderError) {
        if self.batch.report().host_file_changes.is_empty() {
            self.batch.reject();
        }
        let _ = self.reply.send(Err(error));
    }
}

/// Report the session's decision after applying an update.
pub(crate) enum CallbackReply {
    Applied,
    /// A validated plan revision was submitted and approved by the current task policy.
    PlanApproved(u32),
    /// The session state rejected the submission before publishing a revision.
    PlanRejected(String),
}

impl CallbackRequest {
    /// Create a bounded channel for tool requests before submitting the turn.
    pub(crate) fn channel() -> (mpsc::Sender<Self>, mpsc::Receiver<Self>) {
        mpsc::channel(32)
    }

    /// Send the callback update and await the session's reply.
    pub(crate) async fn send(
        sender: &mpsc::Sender<Self>,
        scope: InvocationScope,
        call_id: ToolCallId,
        batch: TurnUpdate,
    ) -> Result<CallbackReply, ProviderError> {
        let (reply, response) = oneshot::channel();
        if let Err(failed) = sender
            .send(Self {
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
    async fn closed_receiver_preserves_committed_file_change()
    -> Result<(), Box<dyn std::error::Error>> {
        for session_rejects in [false, true] {
            let directory = tempfile::tempdir()?;
            let path = directory.path().join("changed.rs");
            let scope = InvocationScope::new(
                crate::session::provider::ThreadIdentity::root("session"),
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
            let updates = super::super::TurnUpdates::default();
            let mut report = super::super::TurnReport::default();
            report.host_file_changes.push(change.clone());
            let batch = updates.record_for_commit(report)?;
            let (sender, mut requests) = CallbackRequest::channel();
            if session_rejects {
                let sent = CallbackRequest::send(&sender, scope, call, batch);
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
                assert!(CallbackRequest::send(&sender, scope, call, batch).await.is_err());
            }
            let (_, batches) = updates.snapshot()?;
            assert!(
                crate::session::checks::CheckReservation::acquire(
                    &(directory.path()).join("harness-state"),
                    directory.path(),
                    crate::session::checks::CheckPurpose::Verify
                )
                .is_err()
            );
            batches[0].report().host_file_changes[0].recorded()?;
            assert!(
                crate::session::checks::CheckReservation::acquire(
                    &(directory.path()).join("harness-state"),
                    directory.path(),
                    crate::session::checks::CheckPurpose::Verify
                )
                .is_ok()
            );
            assert!(!batches[0].is_rejected());
            assert_eq!(
                TurnUpdate::merge_reports(&batches)
                    .ok_or("physical evidence lost")?
                    .host_file_changes,
                vec![change]
            );
        }
        Ok(())
    }
}
