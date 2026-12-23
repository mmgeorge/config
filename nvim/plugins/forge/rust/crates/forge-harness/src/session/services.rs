//! Retain domain services without exposing mutable exchange state to callers.

use crate::session::input::SessionInputQueue;
use crate::session::provider::submission::SubmissionStore;
use std::{path::PathBuf, sync::Arc};

/// Retain services for owner-issued preparation, local policy commits, and resource collection.
#[derive(Clone)]
pub(crate) struct ExecutionServices {
    /// Publish a shutdown failure that requires an explicit retry.
    pub(crate) shutdown_failure: tokio::sync::watch::Sender<Option<String>>,
    /// Reattach and initialize replacements through a weak service callback.
    pub(crate) provider_lifecycle: super::provider_lifecycle::ProviderLifecycle,
    /// Retain ordered session notifications independently of a transient transport sender.
    pub(crate) publications: Arc<super::publication::SessionPublications>,
    /// Session input journal; only the owner applies caller mutations.
    pub(crate) input: Arc<SessionInputQueue>,
    /// Committed provider inputs still owed to this owner.
    pub(crate) pending: Arc<crate::history::pending_messages::PendingInbox>,
    /// Independent native receipt journal used to prove safe retry.
    pub(crate) submissions: Arc<SubmissionStore>,
    /// Shared provider state for generation reads and replacement.
    pub(crate) provider: Arc<crate::session::provider::SessionProvider>,
    /// Root of retained attachments and command storage.
    pub(crate) root: PathBuf,
    /// The state root's history writer, watched for failed write-behind saves.
    pub(crate) history: crate::history::writer::HistoryWriter,
    /// Task authority affected by accepting explicit caller input.
    pub(crate) tasks: Arc<crate::session::tasks::SessionTaskController>,
    /// Revision-scoped question authority revalidated before input dispatch.
    pub(crate) questions: Arc<crate::session::questions::QuestionController>,
    /// Published host state used to notify input scheduling and rendering.
    pub(crate) observer: Arc<crate::session::state::SessionObserver>,
    /// Project committed owner task changes into the existing session document lifetime.
    pub(crate) presentation:
        Arc<std::sync::Mutex<crate::session::presentation::session::SessionPresentation>>,
    /// Existing execution permit source retained during the remaining migration.
    pub(crate) execution: Arc<crate::session::receipts::ExecutionAdmission>,
    /// Legacy request admission, retained only until all callers enter the owner FIFO.
    pub(crate) control: Arc<tokio::sync::Semaphore>,
    /// Existing native wait signal, written by owner transitions during migration.
    pub(crate) cancellation: Arc<crate::session::state::TurnCancellation>,
    /// Session approval resources collected by owner-issued cancellation work.
    pub(crate) permissions: Arc<crate::session::provider::approval::PermissionCoordinator>,
    /// Identified project-check processes collected with current exchange work.
    pub(crate) checks: Arc<crate::session::checks::CheckSupervisor>,
    /// Session task budget used by owner-controlled task creation.
    pub(crate) goal_max_turns: u32,
}

/// Resources a cancellation worker retains during native and host collection.
pub(super) struct StopResources {
    pub(super) session_id: String,
    pub(super) provider: Arc<crate::session::provider::SessionProvider>,
    pub(super) publications: Arc<super::publication::SessionPublications>,
    pub(super) permissions: Arc<crate::session::provider::approval::PermissionCoordinator>,
    pub(super) checks: Arc<crate::session::checks::CheckSupervisor>,
}

impl ExecutionServices {
    /// Capture the resources that can outlive the stop decision.
    pub(super) fn stop_resources(&self) -> StopResources {
        StopResources {
            session_id: self.observer.session_id().to_owned(),
            provider: self.provider.clone(),
            publications: self.publications.clone(),
            permissions: self.permissions.clone(),
            checks: self.checks.clone(),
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
            let store = crate::history::HistoryReader::current(&self.root)?;
            let patch = self
                .presentation
                .lock()
                .map_err(|_| {
                    crate::error::HarnessError::Rejected(
                        "session presentation lock poisoned".to_owned(),
                    )
                })?
                .refresh_settled_task_notice_exchanges(&store, &exchange_ids)?;
            if !patch.is_empty() {
                self.publications.publish_batch(vec![
                    forge_protocol::message::SessionEvent::new(
                        session_id.to_owned(),
                        forge_protocol::contract::SessionEventName::DocumentChanged,
                        patch.notification(),
                    )?,
                ])?;
            }
            Ok(())
        })();
        let _ = updated;
    }
}

/// Share one admitted provider generation without recursively acquiring a fair read lock.
#[derive(Clone)]
pub(super) struct GenerationGuard {
    provider: Arc<crate::session::provider::Provider>,
    _lease: Arc<tokio::sync::OwnedRwLockReadGuard<()>>,
}

impl GenerationGuard {
    /// Capture the provider generation under its retirement lease.
    pub(super) async fn observe(source: &Arc<crate::session::provider::SessionProvider>) -> Self {
        let lease = source.lane.clone().read_owned().await;
        let provider = source.snapshot();
        Self {
            provider,
            _lease: Arc::new(lease),
        }
    }

    /// Get the provider selected under this still-live retirement exclusion.
    pub(super) fn provider(&self) -> &Arc<crate::session::provider::Provider> {
        &self.provider
    }
}
