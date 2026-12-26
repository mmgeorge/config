//! Apply a tool update before replying to the provider.

use super::{InvocationScope, ProviderError, TurnUpdate};
use forge_provider_api::host_tools::ToolCallId;
use tokio::sync::{mpsc, oneshot};

/// Ask the session to apply a tool update.
pub(crate) struct CallbackRequest {
    pub(crate) scope: InvocationScope,
    pub(crate) call_id: ToolCallId,
    pub(crate) batch: UnappliedUpdate,
    pub(crate) reply: oneshot::Sender<Result<CallbackReply, ProviderError>>,
}

/// Reject the update unless the session accepts it, including when its request is dropped unread.
pub(crate) struct UnappliedUpdate(Option<TurnUpdate>);

impl UnappliedUpdate {
    /// Take the update for the session to apply.
    pub(crate) fn accept(mut self) -> TurnUpdate {
        self.0.take().expect("an unapplied update is taken once")
    }
}

impl std::ops::Deref for UnappliedUpdate {
    type Target = TurnUpdate;

    fn deref(&self) -> &Self::Target {
        self.0
            .as_ref()
            .expect("an unapplied update keeps its report")
    }
}

impl Drop for UnappliedUpdate {
    /// Reject unapplied logical intent while retaining evidence of committed filesystem changes.
    fn drop(&mut self) {
        if let Some(update) = &self.0
            && update.report().host_file_changes.is_empty()
        {
            update.reject();
        }
    }
}

impl CallbackRequest {
    /// Reject the update before the provider receives the error.
    pub(crate) fn reject(self, error: ProviderError) {
        drop(self.batch);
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
                batch: UnappliedUpdate(Some(batch)),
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

    /// A request dropped before the session reads it must not leave its submission in the report.
    #[tokio::test]
    async fn dropped_queued_request_rejects_its_submission()
    -> Result<(), Box<dyn std::error::Error>> {
        let scope = InvocationScope::new(
            crate::session::provider::ThreadIdentity::root("session"),
            "exchange",
        );
        let updates = super::super::TurnUpdates::default();
        let batch = updates.record_for_commit(super::super::TurnReport {
            plan_submit: Some(super::super::PlanSubmitRequest {
                reason: None,
                expected_version: 1,
                document: Box::new(crate::plan::test_fixture("garden-plan", "Plant herbs.")),
                resolution_remaining: None,
            }),
            ..Default::default()
        })?;
        let (sender, requests) = CallbackRequest::channel();
        let sent = CallbackRequest::send(&sender, scope, ToolCallId::new("submit")?, batch);
        tokio::pin!(sent);
        assert!(futures_util::poll!(&mut sent).is_pending());
        drop(requests);
        assert!(sent.await.is_err());
        let (_, batches) = updates.snapshot()?;
        assert!(batches[0].is_rejected());
        assert!(TurnUpdate::merge_reports(&batches).is_none());
        Ok(())
    }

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
                assert!(
                    CallbackRequest::send(&sender, scope, call, batch)
                        .await
                        .is_err()
                );
            }
            let (_, batches) = updates.snapshot()?;
            assert!(
                crate::session::checks::CheckReservation::acquire(
                    &(directory.path()).join("harness-state"),
                    directory.path(),
                    crate::workspace_lock::RepositoryAccess::Read
                )
                .is_err()
            );
            batches[0].report().host_file_changes[0].recorded()?;
            assert!(
                crate::session::checks::CheckReservation::acquire(
                    &(directory.path()).join("harness-state"),
                    directory.path(),
                    crate::workspace_lock::RepositoryAccess::Read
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
