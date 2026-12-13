//! Retain host-issued provider operation identity and explicit interruption authority.
use crate::provider::ScopeOwner;

pub(crate) use forge_provider_bridge::operation::{OperationControl, OperationRegistry};
use std::future::Future;

use crate::exchange::core_log::CoreEventLog;
use forge_provider_api::{OperationContext, ProviderError};

/// Preserve the original host scope and native generation of one operation request.
pub(super) struct OperationTarget {
    pub(super) scope: forge_provider_api::EventScope,
    pub(super) binding: Option<forge_provider_api::BindingId>,
}

/// Register an operation and await its native result.
pub(crate) async fn observe<T>(
    core: &CoreEventLog,
    context: &OperationContext,
    target: forge_provider_api::EventScope,
    binding: Option<forge_provider_api::BindingId>,
    work: impl Future<Output = Result<T, ProviderError>>,
) -> Result<T, ProviderError> {
    observe_owned(
        core,
        context,
        OperationTarget {
            scope: target,
            binding,
        },
        work,
    )
    .await
}

/// Register an operation before awaiting its native result.
pub(super) async fn observe_owned<T>(
    core: &CoreEventLog,
    context: &OperationContext,
    target: OperationTarget,
    work: impl Future<Output = Result<T, ProviderError>>,
) -> Result<T, ProviderError> {
    let OperationTarget {
        scope: target,
        binding,
    } = target;
    if let Err(error) =
        core.operations()
            .register(context.id().clone(), target.clone(), binding.clone())
    {
        return Err(error);
    }
    work.await
}
