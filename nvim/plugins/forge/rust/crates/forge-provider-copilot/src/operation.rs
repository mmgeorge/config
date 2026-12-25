//! Keep the caller's identity and deadline across native operations.

use forge_provider_api::{OperationContext, OperationId, ProviderError, ProviderOperation};
use std::{
    future::Future,
    sync::{
        Arc,
        atomic::{AtomicBool, Ordering},
    },
};

tokio::task_local! { static CURRENT: Arc<NativeOperation>; }

type RevocationAction = Arc<dyn Fn() + Send + Sync>;

/// Retain the caller's context and whether its native mutation has started.
pub(super) struct NativeOperation {
    pub context: OperationContext,
    operation: ProviderOperation,
    mutation_started: AtomicBool,
    fence: std::sync::Mutex<Option<RevocationAction>>,
}

impl NativeOperation {
    /// Record a caller's context before its first native mutation.
    pub(super) fn new(context: OperationContext, operation: ProviderOperation) -> Self {
        Self {
            context,
            operation,
            mutation_started: AtomicBool::new(false),
            fence: std::sync::Mutex::new(None),
        }
    }
    /// Report whether this operation reached a native mutation.
    pub(super) fn mutation_started(&self) -> bool {
        self.mutation_started.load(Ordering::Acquire)
    }
    /// Revoke the exact native authority synchronously before asynchronous cleanup can race admission.
    pub(super) fn revoke(&self) {
        let fence = self
            .fence
            .lock()
            .expect("native operation fence is not poisoned")
            .clone();
        if let Some(fence) = fence {
            fence();
        }
    }
    /// Poll owned work under its immutable operation context independently of the caller waiting for it.
    pub(super) async fn scope<T>(self: Arc<Self>, work: impl Future<Output = T>) -> T {
        CURRENT.scope(self, work).await
    }

    fn start_mutation(&self) -> Result<(), ProviderError> {
        self.context.check_admission(self.operation)?;
        self.mutation_started.store(true, Ordering::Release);
        Ok(())
    }
}

/// Copy the current context into a worker that starts a native session or sends input.
pub(super) fn current() -> Option<Arc<NativeOperation>> {
    CURRENT.try_with(Arc::clone).ok()
}

/// Check the caller's deadline and cancellation after locks and discovery requests.
pub(super) fn check() -> Result<(), ProviderError> {
    CURRENT
        .try_with(|admission| admission.context.check_admission(admission.operation))
        .unwrap_or(Ok(()))
}

/// Report whether the current caller has reached a native mutation, if it has a context.
pub(super) fn mutation_started() -> Option<bool> {
    CURRENT.try_with(|operation| operation.mutation_started()).ok()
}

/// Record the native mutation immediately before changing the binding or writing to the SDK.
pub(super) fn start_mutation() -> Result<(), ProviderError> {
    CURRENT
        .try_with(|operation| operation.start_mutation())
        .unwrap_or(Ok(()))
}

/// Check the deadline only for the caller's own mutation so cleanup can still run.
pub(super) fn start_mutation_for(operation: ProviderOperation) -> Result<(), ProviderError> {
    CURRENT
        .try_with(|admission| {
            if admission.operation == operation {
                return admission.start_mutation();
            }
            Ok(())
        })
        .unwrap_or(Ok(()))
}

/// Install a weak, exact-owner revocation barrier before the first native mutation.
pub(super) fn fence(callback: impl Fn() + Send + Sync + 'static) {
    let _ = CURRENT.try_with(|admission| {
        *admission
            .fence
            .lock()
            .expect("native operation fence is not poisoned") = Some(Arc::new(callback));
    });
}

/// Get the host-issued identity without allocating another adapter operation identity.
pub(super) fn id() -> Result<OperationId, ProviderError> {
    CURRENT
        .try_with(|admission| admission.context.id().clone())
        .map_err(|_| {
            forge_provider_api::ProviderOperationError::new(
                ProviderOperation::Inspect,
                forge_provider_api::ProviderErrorKind::OperationConflict,
            )
            .into()
        })
}

/// Pass the original operation context into a retained native worker.
pub(super) async fn scope<T>(
    admission: Option<Arc<NativeOperation>>,
    work: impl Future<Output = T>,
) -> T {
    match admission {
        Some(admission) => admission.scope(work).await,
        None => work.await,
    }
}

/// Wait for native work within the original caller's deadline, if it supplied one.
pub(super) async fn wait<T>(work: impl Future<Output = T>) -> Result<T, ProviderError> {
    let Ok((operation, Some(deadline))) = CURRENT
        .try_with(|native| (native.operation, native.context.deadline()))
    else {
        return Ok(work.await);
    };
    tokio::time::timeout_at(deadline, work)
        .await
        .map_err(|error| {
            forge_provider_api::ProviderError::from(
                forge_provider_api::ProviderOperationError::new(
                    operation,
                    forge_provider_api::ProviderErrorKind::Timeout,
                )
                .at_phase(
                    forge_provider_api::ProviderPhase::ReadingResult,
                    forge_provider_api::FailureDisposition::Uncertain,
                ),
            )
            .with_source(error)
        })
}
