//! Retain domain services without exposing mutable exchange state to callers.

use crate::session::provider::submission::SubmissionStore;
use std::sync::Arc;

/// Resources shared between the host and the session loop.
pub(crate) struct SessionServices {
    /// Publish a shutdown failure that requires an explicit retry.
    pub(crate) shutdown_failure: tokio::sync::watch::Sender<Option<String>>,
    /// Open a replacement provider thread and attach its listener.
    pub(crate) reopen_thread: super::provider_lifecycle::OpenProviderThread,
    /// Retain ordered session notifications independently of a transient transport sender.
    pub(crate) publications: Arc<super::publication::SessionPublications>,
    /// Native send attempts used to decide whether a retry is safe.
    pub(crate) submissions: Arc<SubmissionStore>,
    /// Provider selected for this session.
    pub(crate) provider: Arc<crate::session::provider::SessionProvider>,
    /// The state root's history writer, watched for failed write-behind saves.
    pub(crate) history: crate::history::writer::HistoryWriter,
    /// Active goal or plan.
    pub(crate) tasks: Arc<crate::session::tasks::SessionTasks>,
    /// Published host state used to notify input scheduling and rendering.
    pub(crate) observer: Arc<crate::session::SessionObserver>,
    /// Single provider turn slot.
    pub(crate) provider_slot: Arc<crate::session::provider_slot::ProviderSlot>,
    /// Serialize commands that require exclusive access.
    pub(crate) control: Arc<tokio::sync::Semaphore>,
    /// Cancellation signal for the current turn.
    pub(crate) cancellation: Arc<crate::session::TurnCancellation>,
    /// Turn budget for new goals.
    pub(crate) goal_max_turns: u32,
}

/// Resources a cancellation worker retains during native and host collection.
pub(super) struct StopResources {
    pub(super) session_id: String,
    pub(super) provider: Arc<crate::session::provider::SessionProvider>,
    pub(super) publications: Arc<super::publication::SessionPublications>,
    pub(super) permissions: Arc<crate::session::provider::approval::Approvals>,
    pub(super) checks: Arc<crate::session::checks::CheckSupervisor>,
}

impl SessionServices {
    /// Capture the resources that can outlive the stop decision.
    pub(super) fn stop_resources(&self) -> StopResources {
        StopResources {
            session_id: self.observer.session_id().to_owned(),
            provider: self.provider.clone(),
            publications: self.publications.clone(),
            permissions: self.observer.approvals.clone(),
            checks: self.observer.check_runner.clone(),
        }
    }

    /// Check whether the current binding has lost native admission.
    pub(super) fn binding_lost(&self) -> bool {
        self.provider.snapshot().session_lost()
    }

    /// Publish changed settled task notices independently of the command's durable result.
    pub(super) fn publish_settled_task_notices(&self, mut exchange_ids: Vec<String>) {
        if exchange_ids.is_empty() {
            return;
        }
        exchange_ids.sort_unstable();
        exchange_ids.dedup();
        let session_id = self.observer.session_id();
        let updated = (|| -> crate::error::Result<()> {
            let store = crate::history::ReadStore::current(&self.observer.data_root)?;
            let patch = self.observer
                .timeline
                .lock()
                .map_err(|_| {
                    crate::error::HarnessError::Rejected(
                        "session timeline lock poisoned".to_owned(),
                    )
                })?
                .refresh_settled_task_notice_exchanges(&store, &exchange_ids)?;
            if let Some(event) = patch.document_event()? {
                self.publications.publish_batch(vec![event])?;
            }
            Ok(())
        })();
        if let Err(error) = updated {
            tracing::warn!(session_id, %error, "could not refresh saved task notices");
        }
    }
}
