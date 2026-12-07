//! Retain domain services without exposing mutable exchange state to callers.

use crate::input::SessionInputQueue;
use crate::provider::submission::SubmissionStore;
use std::{path::PathBuf, sync::Arc};

/// Retain services for owner-issued preparation, local policy commits, and resource collection.
#[derive(Clone)]
pub(crate) struct OwnerServices {
    /// Reattach and initialize replacements through a weak service callback.
    pub(crate) provider_lifecycle: super::provider_lifecycle::ProviderLifecycle,
    /// Retain ordered session notifications independently of a transient transport sender.
    pub(crate) publications: Arc<super::publication::SessionPublications>,
    /// Session input journal; only the owner applies caller mutations.
    pub(crate) input: Arc<SessionInputQueue>,
    /// Immutable host results, isolated from caller input and editor queue controls.
    pub(crate) check_inbox: Arc<SessionInputQueue>,
    /// Independent native receipt journal used to prove safe retry.
    pub(crate) submissions: Arc<SubmissionStore>,
    /// Current provider generation, selected only while its retirement permit is held.
    pub(crate) provider: Arc<std::sync::RwLock<Arc<crate::provider::Provider>>>,
    /// Exclude binding replacement throughout native receipt reconciliation.
    pub(crate) provider_lane: Arc<tokio::sync::RwLock<()>>,
    /// Published effective configuration used by read-only discovery and future input preparation.
    pub(crate) catalog: Arc<tokio::sync::RwLock<crate::provider::ProviderCatalogRequest>>,
    /// Invalidate stale resource discovery when the owner publishes a committed configuration.
    pub(crate) resource_revision: Arc<std::sync::atomic::AtomicU64>,
    /// Root of retained attachments and command storage.
    pub(crate) root: PathBuf,
    /// The state root's history writer, watched for failed write-behind saves.
    pub(crate) history: crate::storage::writer::HistoryWriter,
    /// Task authority affected by accepting explicit caller input.
    pub(crate) tasks: Arc<crate::task::SessionTaskController>,
    /// Revision-scoped question authority revalidated before input dispatch.
    pub(crate) questions: Arc<crate::question::QuestionController>,
    /// Published host state used to notify input scheduling and rendering.
    pub(crate) observer: Arc<crate::broker::BrokerObserver>,
    /// Project committed owner task changes into the existing session document lifetime.
    pub(crate) presentation: Arc<std::sync::Mutex<crate::buffer::session::SessionPresentation>>,
    /// Existing execution permit source retained during the remaining migration.
    pub(crate) execution: Arc<crate::command::ExecutionAdmission>,
    /// Legacy request admission, retained only until all callers enter the owner FIFO.
    pub(crate) control: Arc<tokio::sync::Semaphore>,
    /// Existing native wait signal, written by owner transitions during migration.
    pub(crate) cancellation: Arc<crate::broker::TurnCancellation>,
    /// Session approval resources collected by owner-issued cancellation work.
    pub(crate) permissions: Arc<crate::provider::approval::PermissionCoordinator>,
    /// Child resource ownership retained throughout collection.
    pub(crate) children: Arc<crate::agent::AgentCoordinator>,
    /// Identified project-check processes collected with current exchange work.
    pub(crate) checks: Arc<crate::checks::CheckSupervisor>,
    /// Session task budget used by owner-controlled task creation.
    pub(crate) goal_max_turns: u32,
}

impl OwnerServices {
    /// Publish changed settled task notices independently of the command's durable result.
    pub(super) fn publish_settled_task_notices(&self, mut exchange_ids: Vec<String>) {
        if exchange_ids.is_empty() {
            return;
        }
        exchange_ids.sort_unstable();
        exchange_ids.dedup();
        let session_id = self.observer.session_id();
        let updated = (|| -> anyhow::Result<()> {
            let store = crate::storage::HistoryReader::current(&self.root)?;
            let patch = self
                .presentation
                .lock()
                .map_err(|_| anyhow::anyhow!("session presentation lock poisoned"))?
                .refresh_settled_task_notice_exchanges(&store, &exchange_ids)?;
            if !patch.is_empty() {
                self.publications
                    .publish_batch(vec![forge_protocol::message::SessionEvent {
                        session_id: session_id.to_owned(),
                        event: "document_changed".into(),
                        payload: patch.notification(),
                    }])?;
            }
            Ok(())
        })();
        if let Err(error) = updated {
            tracing::error!(session_id, %error, "could not publish settled task notices");
        }
    }

    /// Resolve an admitted delivery identity without exposing the internal inbox to callers.
    pub(super) fn input_store(&self, id: &str) -> Result<&SessionInputQueue, anyhow::Error> {
        if self.check_inbox.owns(id)? {
            Ok(&self.check_inbox)
        } else {
            Ok(&self.input)
        }
    }
    /// Replace the provider catalog and advance the resource revision its readers watch.
    pub(crate) async fn catalog_publish(&self, catalog: crate::provider::ProviderCatalogRequest) {
        *self.catalog.write().await = catalog;
        self.resource_revision
            .fetch_add(1, std::sync::atomic::Ordering::AcqRel);
    }

    /// Capture the provider only after excluding retirement for all cloned users of this permit.
    pub(super) async fn observe_provider_generation(&self) -> ProviderGenerationPermit {
        let lease = self.provider_lane.clone().read_owned().await;
        let provider = self
            .provider
            .read()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .clone();
        ProviderGenerationPermit {
            provider,
            _lease: Arc::new(lease),
        }
    }
}

/// Share one admitted provider generation without recursively acquiring a fair read lock.
#[derive(Clone)]
pub(super) struct ProviderGenerationPermit {
    provider: Arc<crate::provider::Provider>,
    _lease: Arc<tokio::sync::OwnedRwLockReadGuard<()>>,
}

impl ProviderGenerationPermit {
    /// Get the provider selected under this still-live retirement exclusion.
    pub(super) fn provider(&self) -> &Arc<crate::provider::Provider> {
        &self.provider
    }
}
