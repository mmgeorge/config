//! Fork, compact and rewind native history, and stop forks and compactions at shutdown.
use crate::session::provider::{ThreadIdentity, ThreadScope};

use std::{
    collections::HashMap,
    future::Future,
    sync::{Arc, Mutex},
};

use forge_provider_api::{
    BindingId, Compaction, CompactionRequest, EventScope, FailureDisposition, OperationId,
    ProviderError, ProviderErrorKind, ProviderOperation, ProviderOperationError, ProviderPhase,
    SessionForkRequest,
};
use tokio::sync::OnceCell;
use tokio_util::sync::CancellationToken;

use super::super::operation::{self, OperationControl};
use super::{BindingProgress, Provider};

/// Keep each fork repeatable, and interrupt forks and compactions when the provider closes.
#[derive(Default)]
pub(super) struct HistoryOperations {
    forks: Mutex<HashMap<OperationId, Arc<RetainedFork>>>,
    pub(super) closing: CancellationToken,
}

struct RetainedFork {
    control: OperationControl,
    request: OnceCell<SessionForkRequest>,
}

impl HistoryOperations {
    /// Fork once per ID. A retry sends the first prepared request, not one with later settings.
    pub(super) async fn fork(
        &self,
        collection: &super::BindingCollection,
        id: OperationId,
        prepare: impl Future<Output = Result<SessionForkRequest, ProviderError>>,
    ) -> Result<forge_provider_api::ProviderSessionId, ProviderError> {
        let retained = self.retain_fork(id)?;
        let request = retained.request.get_or_try_init(|| prepare).await?;
        let context = retained.control.context();
        operation::run(
            ProviderOperation::ThreadFork,
            &context,
            EventScope::SessionOperation {
                thread_id: forge_provider_api::ThreadId::from(request.target.thread()),
                operation_id: context.id().clone(),
            },
            None,
            collection
                .fork_source(&request.source)?
                .thread_fork(context.clone(), request.clone()),
        )
        .await
    }

    /// Reject new forks, then interrupt every fork and compaction before shutdown waits for them.
    pub(super) fn close(&self) {
        let forks = self.lock_forks();
        self.closing.cancel();
        for fork in forks.values() {
            fork.control.cancel();
        }
    }

    fn retain_fork(&self, id: OperationId) -> Result<Arc<RetainedFork>, ProviderError> {
        let mut forks = self.lock_forks();
        // `close` cancels while it holds this lock, so no fork can miss that cancellation.
        if self.closing.is_cancelled() {
            return Err(ProviderOperationError::new(
                ProviderOperation::ThreadFork,
                ProviderErrorKind::BindingClosed,
            )
            .at_phase(ProviderPhase::Admission, FailureDisposition::Invalidated)
            .into());
        }
        if let Some(fork) = forks.get(&id) {
            return Ok(fork.clone());
        }
        let fork = Arc::new(RetainedFork {
            control: OperationControl::new(ProviderOperation::ThreadFork, id.clone())?,
            request: OnceCell::new(),
        });
        forks.insert(id, fork.clone());
        Ok(fork)
    }

    fn lock_forks(&self) -> std::sync::MutexGuard<'_, HashMap<OperationId, Arc<RetainedFork>>> {
        self.forks
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
    }
}

/// Wait for the compaction events through the watermark reported by the binding.
pub(super) async fn compact_at_binding(
    provider: &Provider,
    context: &forge_provider_api::OperationContext,
    identity: ThreadIdentity,
    binding: &BindingId,
    progress: &BindingProgress,
) -> Result<Compaction, ProviderError> {
    let scope = EventScope::SessionOperation {
        thread_id: forge_provider_api::ThreadId::from(identity),
        operation_id: context.id().clone(),
    };
    let result = operation::run(
        ProviderOperation::ThreadCompact,
        context,
        scope.clone(),
        Some(binding.clone()),
        provider.binding_collection
            .session(binding)
            .thread_compact(context.clone(), CompactionRequest { scope }),
    )
    .await?;
    tokio::select! {
        // Preserve already-consumed completion evidence when cancellation arrives afterward.
        biased;
        result = progress.wait_for_watermark(result.watermark) => result?,
        interruption = context.interrupted() => return Err(interruption.failure(
            ProviderOperation::ThreadCompact,
            ProviderPhase::ReadingResult,
            FailureDisposition::Uncertain,
        )),
    }
    Ok(result.compaction)
}

/// Discard accepted context before dispatching a rewind to the original binding.
pub(super) async fn rewind_at_binding(
    provider: &Provider,
    identity: ThreadIdentity,
    binding: BindingId,
    after: Option<forge_provider_api::CheckpointId>,
) -> Result<(), ProviderError> {
    // A rewind, even an uncertain one, may remove context delivered after its boundary.
    if let Some(thread) = provider.threads.lock().await.get(&identity) {
        thread.clear_context();
    }
    let control = OperationControl::fresh(ProviderOperation::ThreadRewind)?;
    let context = control.context();
    operation::run(
        ProviderOperation::ThreadRewind,
        &context,
        forge_provider_api::EventScope::Binding {
            thread_id: forge_provider_api::ThreadId::from(identity),
        },
        Some(binding.clone()),
        provider.binding_collection.session(&binding).thread_rewind(
            context.clone(),
            forge_provider_api::ThreadRewindRequest { after },
        ),
    )
    .await
}
