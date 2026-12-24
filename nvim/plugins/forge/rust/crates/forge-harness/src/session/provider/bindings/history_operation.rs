//! Retain immutable history requests and their original cancellation authority together.
use crate::session::provider::ThreadScope;

use std::{
    collections::HashMap,
    future::Future,
    sync::{Arc, Mutex},
};

use crate::session::provider::ThreadIdentity;
use forge_provider_api::{
    BindingId, Compaction, CompactionRequest, EventScope, OperationId, ProviderError,
    ProviderOperationError, ProviderErrorKind, ProviderOperation, SessionForkRequest,
};
use tokio::sync::OnceCell;

use super::super::operation::{self, OperationControl};
use super::event_reader::wait_for_watermark;
use super::{Provider, ProviderRequest, ProviderThread, failure, failure_with_source};

#[derive(Clone, Copy, Eq, PartialEq)]
enum HistoryKind {
    Fork,
    Compact,
}

impl HistoryKind {
    /// Get the operation category whose identity this record owns.
    fn operation(self) -> ProviderOperation {
        match self {
            Self::Fork => ProviderOperation::ThreadFork,
            Self::Compact => ProviderOperation::ThreadCompact,
        }
    }
}

#[derive(Clone)]
enum HistoryOperation {
    Fork(Arc<RetainedRequest<SessionForkRequest>>),
    Compact(Arc<RetainedRequest<PreparedCompaction>>),
}

impl HistoryOperation {
    /// Get the cancellation and deadline authority retained before preparation starts.
    fn control(&self) -> &OperationControl {
        match self {
            Self::Fork(request) => &request.control,
            Self::Compact(request) => &request.control,
        }
    }
}

enum HistoryState {
    Open(HashMap<OperationId, HistoryOperation>),
    Closed(HashMap<OperationId, HistoryOperation>),
}

struct RetainedRequest<T> {
    control: OperationControl,
    request: OnceCell<T>,
}

/// Bind compaction to the exact reader whose watermark must settle, including after replacement.
struct CompactionTarget {
    thread: Arc<ProviderThread>,
    identity: ThreadIdentity,
    binding: BindingId,
}

struct PreparedCompaction {
    target: CompactionTarget,
    request: CompactionRequest,
}

/// Own each history operation's first prepared request until the provider bridge is collected.
pub(super) struct HistoryOperations {
    state: Mutex<HistoryState>,
}

impl Default for HistoryOperations {
    fn default() -> Self {
        Self {
            state: Mutex::new(HistoryState::Open(HashMap::new())),
        }
    }
}

impl HistoryOperations {
    /// Observe the original fork; retries never reload resources or substitute later settings.
    pub(super) async fn fork(
        &self,
        collection: &super::BindingCollection,
        core: &Arc<crate::session::provider::operation::OperationRegistry>,
        id: OperationId,
        prepare: impl Future<Output = Result<SessionForkRequest, ProviderError>>,
        cancellation: Option<&tokio_util::sync::CancellationToken>,
    ) -> Result<forge_provider_api::ProviderForkResult, ProviderError> {
        let operation = self.operation(id, HistoryKind::Fork)?;
        let HistoryOperation::Fork(retained) = operation else {
            unreachable!("operation kind was checked before returning the retained record")
        };
        let fork = async {
            let request = retained.request.get_or_try_init(|| prepare).await?;
            let context = retained.control.context();
            operation::observe(
                core,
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
        };
        let Some(cancellation) = cancellation else {
            return fork.await;
        };
        tokio::pin!(fork);
        tokio::select! {
            biased;
            () = cancellation.cancelled() => retained.control.cancel(),
            result = &mut fork => return result,
        }
        fork.await
    }

    /// Observe compaction and consume its original reader through the returned watermark.
    async fn compact(
        &self,
        collection: &super::BindingCollection,
        core: &Arc<crate::session::provider::operation::OperationRegistry>,
        id: OperationId,
        prepare: impl Future<Output = Result<CompactionTarget, ProviderError>>,
    ) -> Result<Compaction, ProviderError> {
        let operation = self.operation(id, HistoryKind::Compact)?;
        let HistoryOperation::Compact(retained) = operation else {
            unreachable!("operation kind was checked before returning the retained record")
        };
        let context = retained.control.context();
        let prepared = retained
            .request
            .get_or_try_init(|| async {
                let target = prepare.await?;
                Ok::<_, ProviderError>(PreparedCompaction {
                    request: CompactionRequest {
                        scope: EventScope::SessionOperation {
                            thread_id: forge_provider_api::ThreadId::from(target.identity.clone()),
                            operation_id: context.id().clone(),
                        },
                    },
                    target,
                })
            })
            .await?;
        let result = operation::observe(
            core,
            ProviderOperation::ThreadCompact,
            &context,
            prepared.request.scope.clone(),
            Some(prepared.target.binding.clone()),
            collection
                .session(&prepared.target.binding)
                .thread_compact(context.clone(), prepared.request.clone()),
        )
        .await?;
        tokio::select! {
            // Preserve already-consumed completion evidence when cancellation arrives afterward.
            biased;
            result = wait_for_watermark(&prepared.target.thread, result.watermark) => result?,
            interruption = context.interrupted() => return Err(interruption.failure(
                ProviderOperation::ThreadCompact,
                forge_provider_api::ProviderPhase::Observation,
                forge_provider_api::FailureDisposition::Uncertain,
            )),
        }
        Ok(result.compaction)
    }

    /// Close preparation admission and interrupt every retained record before bridge shutdown waits.
    pub(super) fn close(&self) {
        let mut state = self
            .state
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        let (HistoryState::Open(operations) | HistoryState::Closed(operations)) =
            std::mem::replace(&mut *state, HistoryState::Closed(HashMap::new()));
        for operation in operations.values() {
            operation.control().cancel();
        }
        *state = HistoryState::Closed(operations);
    }

    /// Reserve a typed record before awaiting preparation; reject cross-kind identity reuse first.
    fn operation(
        &self,
        id: OperationId,
        kind: HistoryKind,
    ) -> Result<HistoryOperation, ProviderError> {
        let mut state = self
            .state
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        let HistoryState::Open(operations) = &mut *state else {
            return Err(
                ProviderOperationError::new(kind.operation(), ProviderErrorKind::BindingClosed)
                    .at_phase(
                        forge_provider_api::ProviderPhase::Admission,
                        forge_provider_api::FailureDisposition::Invalidated,
                    )
                    .into(),
            );
        };
        if let Some(operation) = operations.get(&id) {
            if operation.control().operation() != kind.operation() {
                return Err(ProviderOperationError::new(
                    kind.operation(),
                    ProviderErrorKind::OperationConflict,
                )
                .into());
            }
            return Ok(operation.clone());
        }
        let control = OperationControl::new(kind.operation(), id.clone())?;
        let operation = match kind {
            HistoryKind::Fork => HistoryOperation::Fork(Arc::new(RetainedRequest {
                control,
                request: OnceCell::new(),
            })),
            HistoryKind::Compact => HistoryOperation::Compact(Arc::new(RetainedRequest {
                control,
                request: OnceCell::new(),
            })),
        };
        operations.insert(id, operation.clone());
        Ok(operation)
    }
}

impl Provider {
    /// Rewind the native thread so it ends at `after`, opening or resuming its binding.
    ///
    /// Each call is a fresh operation: the native rewind is idempotent, so a repeated rollback after
    /// an uncertain failure sends the same request rather than replaying a retained outcome.
    pub async fn thread_rewind(
        &self,
        request: ProviderRequest,
        after: Option<String>,
    ) -> Result<(), ProviderError> {
        self.ensure_admission(ProviderOperation::ThreadRewind)?;
        let rejected = || {
            failure(
                ProviderOperation::ThreadRewind,
                ProviderErrorKind::Rejected,
            )
        };
        let after = after
            .map(forge_provider_api::CheckpointId::new)
            .transpose()
            .map_err(|error| rejected().with_source(error))?;
        let identity = request
            .thread()
            .map_err(|error| rejected().with_source(error))?;
        let _admission = self.provider_shared().await;
        let _thread_lock = self.lock_thread_shared(&identity).await;
        self.admit_binding_open(&identity)?;
        let thread = self.thread(identity.clone()).await;
        let bound = self.open_binding(&identity, &thread, &request).await?;
        self.rewind_at_binding(identity, bound.binding.id.clone(), after)
            .await
    }

    /// Compact the retained target without resolving a different binding on retry.
    pub async fn thread_compact(
        &self,
        request: super::super::ProviderCompactionRequest,
    ) -> Result<forge_provider_api::Compaction, ProviderError> {
        let identity = request.request.thread().map_err(|error| {
            failure_with_source(
                ProviderOperation::ThreadCompact,
                ProviderErrorKind::Rejected,
                error,
            )
        })?;
        let _admission = self.provider_shared().await;
        let _thread_lock = self.lock_thread_shared(&identity).await;
        self.ensure_admission(ProviderOperation::ThreadCompact)?;
        let id = forge_provider_api::OperationId::new(request.id)?;
        self.history_operations
            .compact(&self.binding_collection, &self.operations, id, async {
                self.admit_binding_open(&identity)?;
                let thread = self.thread(identity.clone()).await;
                let bound = self.open_binding(&identity, &thread, &request.request).await?;
                let binding = bound.binding.id.clone();
                // Compaction summarizes delivered context, so the next turn sends it again.
                thread.clear_context();
                Ok(CompactionTarget {
                    thread,
                    identity,
                    binding,
                })
            })
            .await
    }

    async fn rewind_at_binding(
        &self,
        identity: ThreadIdentity,
        binding: BindingId,
        after: Option<forge_provider_api::CheckpointId>,
    ) -> Result<(), ProviderError> {
        // A rewind, even an uncertain one, may remove context delivered after its boundary.
        if let Some(thread) = self.threads.lock().await.get(&identity) {
            thread.clear_context();
        }
        let control = OperationControl::fresh(ProviderOperation::ThreadRewind)?;
        let context = control.context();
        operation::observe(
            &self.operations,
            ProviderOperation::ThreadRewind,
            &context,
            forge_provider_api::EventScope::Binding {
                thread_id: forge_provider_api::ThreadId::from(identity),
            },
            Some(binding.clone()),
            self.binding_collection.session(&binding).thread_rewind(
                context.clone(),
                forge_provider_api::ThreadRewindRequest { after },
            ),
        )
        .await
    }
}
