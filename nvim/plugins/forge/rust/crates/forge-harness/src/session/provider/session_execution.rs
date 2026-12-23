//! Reduce admitted input attempts and the sole native turn completion.

mod cleanup;
mod inbox;
mod runtime;
pub(crate) use cleanup::{
    CleanupError, CleanupJoinFailure, CleanupWorkFailure, CleanupWorkKind, RetainedCleanupFailure,
};
pub(crate) use inbox::{EventQueue, ForegroundClaim, NativeAvailabilityReceipt, ObservationEnd};
pub(crate) use runtime::{
    ContinuationAttempt, ExchangeCollection, HostEffectAdmission, HostEffectGuard, HostEffectId,
    HostEffectKind, HostEffectOutput, NativeReady, OwnerCloseReason, RegistryError,
    ResultEffectAdmission, SettlementCell, SettlementCheckout, SettlementError, SettlementTicket,
    ThreadExecution, ThreadRegistry,
};

pub(crate) use forge_provider_bindings::session_execution::{
    DeliveryState, ExecutionReadiness, ExecutionState,
};

/// Losing the binding did not confirm that its host effects stopped.
#[derive(Debug, thiserror::Error)]
#[error("host effect collection could not be confirmed after binding loss")]
pub(crate) struct HostEffectsUnconfirmed;
