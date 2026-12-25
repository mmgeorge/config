//! Retain domain services without exposing mutable exchange state to callers.

use crate::session::{command::CommandError, provider::submission::SubmissionStore};
use std::sync::Arc;
use std::time::Duration;
use tokio::{sync::OwnedSemaphorePermit, task::JoinHandle};

/// Resources shared between the host and the session loop.
pub(crate) struct SessionServices {
    /// Report a shutdown failure that requires an explicit retry.
    pub(crate) shutdown_failure: tokio::sync::watch::Sender<Option<String>>,
    /// Open a replacement provider thread and attach its listener.
    pub(crate) reopen_thread: super::provider_lifecycle::OpenProviderThread,
    /// Send ordered session events through the editor connection.
    pub(crate) editor: Arc<super::editor::SessionEditor>,
    /// Native send attempts used to decide whether a retry is safe.
    pub(crate) submissions: Arc<SubmissionStore>,
    /// Provider selected for this session.
    pub(crate) provider: Arc<crate::session::provider::SessionProvider>,
    /// The state root's history writer, watched for failed write-behind saves.
    pub(crate) history: crate::history::writer::HistoryWriter,
    /// Active goal or plan.
    pub(crate) tasks: Arc<crate::session::tasks::SessionTasks>,
    pub(crate) view: Arc<super::SessionView>,
    pub(crate) name: Arc<super::name::SessionName>,
    pub(crate) providers: forge_provider_api::registry::ProviderCatalog,
    pub(crate) provider_events: Arc<super::provider::SessionEvents>,
    /// Single provider turn slot.
    pub(crate) provider_slot: Arc<crate::session::provider_slot::ProviderSlot>,
    /// Serialize commands that require exclusive access.
    pub(crate) command_lock: Arc<tokio::sync::Semaphore>,
    /// Cancellation signal for the current turn.
    pub(crate) cancellation: Arc<crate::session::TurnCancellation>,
    /// Turn budget for new goals.
    pub(crate) goal_max_turns: u32,
}

/// Resources a cancellation worker retains during native and host collection.
pub(super) struct StopResources {
    pub(super) session_id: String,
    pub(super) provider: Arc<crate::session::provider::SessionProvider>,
    pub(super) editor: Arc<super::editor::SessionEditor>,
    pub(super) permissions: Arc<crate::session::provider::approval::Approvals>,
    pub(super) checks: Arc<crate::session::checks::CheckSupervisor>,
}

impl SessionServices {
    /// Acquire the command lock while the session continues handling input and Stop.
    pub(super) fn lock_command(&self) -> JoinHandle<Result<OwnedSemaphorePermit, CommandError>> {
        let command_lock = Arc::clone(&self.command_lock);
        tokio::spawn(async move {
            tokio::time::timeout(Duration::from_secs(60), command_lock.acquire_owned())
                .await
                .ok()
                .and_then(Result::ok)
                .ok_or(CommandError::ProviderBusy)
        })
    }

    /// Capture the resources that can outlive the stop decision.
    pub(super) fn stop_resources(&self) -> StopResources {
        StopResources {
            session_id: self.view.session_id().to_owned(),
            provider: self.provider.clone(),
            editor: self.editor.clone(),
            permissions: self.view.approvals.clone(),
            checks: self.view.check_runner.clone(),
        }
    }

    /// Check whether the current binding has lost native admission.
    pub(super) fn binding_lost(&self) -> bool {
        self.provider.snapshot().session_lost()
    }

    /// Refresh transcript rows for saved task notices.
    pub(super) fn refresh_task_notices(&self, mut exchange_ids: Vec<String>) {
        if exchange_ids.is_empty() {
            return;
        }
        exchange_ids.sort_unstable();
        exchange_ids.dedup();
        let session_id = self.view.session_id();
        let updated = (|| -> crate::error::Result<()> {
            let store = crate::history::ReadStore::current(&self.view.data_root)?;
            let patch = self.view
                .timeline
                .lock()
                .map_err(|_| {
                    crate::error::HarnessError::Rejected(
                        "session timeline lock poisoned".to_owned(),
                    )
                })?
                .refresh_settled_task_notice_exchanges(&store, &exchange_ids)?;
            if let Some(event) = patch.document_event()? {
                self.editor.send(event)?;
            }
            Ok(())
        })();
        if let Err(error) = updated {
            tracing::warn!(session_id, %error, "could not refresh saved task notices");
        }
    }
}
