use forge_provider_api::{OperationContext, ProviderError, ProviderOperation};
use std::{
    future::Future,
    sync::{
        Arc,
        atomic::{AtomicBool, Ordering},
    },
};

/// Propagate the host deadline only through one retained operation's native calls.
/// Spawned invocation/background readers intentionally own independent lifetimes after admission.
pub(super) struct NativeContext {
    /// Retain the immutable host deadline and explicit cancellation observer.
    pub(super) context: OperationContext,
    /// Attribute native failures to the semantic operation requested by the host.
    pub(super) operation: ProviderOperation,
    changed: AtomicBool,
}

impl NativeContext {
    /// Create the dispatch boundary used by interruption classification and cleanup ownership.
    pub(super) fn new(context: OperationContext, operation: ProviderOperation) -> Arc<Self> {
        Arc::new(Self {
            context,
            operation,
            changed: AtomicBool::new(false),
        })
    }
    /// Get whether native mutation or observer ownership handoff may have happened.
    pub(super) fn changed(&self) -> bool {
        self.changed.load(Ordering::Acquire)
    }
    /// Record the first possible mutation before crossing its native dispatch boundary.
    pub(super) fn mark_changed(&self) {
        self.changed.store(true, Ordering::Release);
    }
}

tokio::task_local! { static NATIVE_CONTEXT: Option<Arc<NativeContext>>; }

/// Scope a retained worker's native calls to its immutable host context.
pub(super) async fn scope<T>(context: Arc<NativeContext>, work: impl Future<Output = T>) -> T {
    NATIVE_CONTEXT.scope(Some(context), work).await
}

/// Collect interrupted native ownership independently of the operation's expired observation deadline.
pub(super) async fn cleanup<T>(work: impl Future<Output = T>) -> T {
    NATIVE_CONTEXT.scope(None, work).await
}

/// Get the current operation without allowing descendants to inherit its completion deadline implicitly.
pub(super) fn current() -> Option<Arc<NativeContext>> {
    NATIVE_CONTEXT.try_with(Clone::clone).ok().flatten()
}

/// Reject a new native mutation immediately before dispatch, without altering cached operation outcomes.
pub(super) fn check() -> Result<(), ProviderError> {
    match current() {
        Some(context) => context.context.check_admission(context.operation),
        None => Ok(()),
    }
}

/// Mark an adapter-local observer handoff as the point after which interruption requires invalidation.
pub(super) fn mark_changed() {
    if let Some(context) = current() {
        context.mark_changed();
    }
}
