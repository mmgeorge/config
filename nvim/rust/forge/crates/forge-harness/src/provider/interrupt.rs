use super::{InvocationScope, ProviderError};

/// Track the adapter call independently of dispatch, host collection, and watermark observation.
#[derive(Clone, Default)]
pub(crate) enum NativeInterrupt {
    /// No adapter call has started.
    #[default]
    NotStarted,
    /// The adapter call awaits an answer.
    Pending {
        scope: InvocationScope,
        started_at: tokio::time::Instant,
    },
    /// The adapter answered for this invocation.
    Answered {
        scope: InvocationScope,
        result: Result<(), ProviderError>,
    },
}

/// Determine whether a failed interrupt response implicates its address or receipt.
pub(crate) fn interrupt_ownership_failure(error: &ProviderError) -> bool {
    match error.outcome() {
        ProviderError::Observation(_) => true,
        ProviderError::Failure { failure, .. } => matches!(
            failure.kind(),
            forge_provider_api::ProviderFailureKind::WrongInvocation
                | forge_provider_api::ProviderFailureKind::SessionMissing
                | forge_provider_api::ProviderFailureKind::BindingClosed
        ),
        _ => false,
    }
}
