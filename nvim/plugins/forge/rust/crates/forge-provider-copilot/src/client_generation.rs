//! Scope native health and recovery proofs to one shared SDK client.

use super::file_change::SpillDirectory;
use std::sync::Arc;
use std::sync::atomic::{AtomicBool, Ordering};

use copilot_sdk::Client;
use forge_provider_api::ProviderError;
use forge_provider_api::lifecycle::ExecutionError;

/// Share one transport's sticky health and collection state.
#[derive(Clone)]
pub(crate) struct ClientGeneration(Arc<GenerationState>);

struct GenerationState {
    spill_directory: Option<Arc<SpillDirectory>>,
    stopped: AtomicBool,
    disconnected: tokio_util::sync::CancellationToken,
}

impl ClientGeneration {
    /// Bind fresh health to exactly one SDK client allocation.
    pub(super) fn new(client: Client, spill_directory: Option<SpillDirectory>) -> Self {
        Self(Arc::new(GenerationState {
            spill_directory: spill_directory.map(Arc::new),
            stopped: AtomicBool::new(false),
            disconnected: client.connection_closed(),
        }))
    }

    /// Get the spill directory owned by this exact SDK client, if configured.
    pub(super) fn spill_directory(&self) -> Option<Arc<SpillDirectory>> {
        self.0.spill_directory.clone()
    }

    /// Get whether this generation is fenced by failure or its SDK stop has completed.
    pub(crate) fn is_stopped(&self) -> bool {
        self.disconnected() || self.0.stopped.load(Ordering::Acquire)
    }

    /// Check shared SDK connection health without using a session subscription as proof.
    pub(crate) fn disconnected(&self) -> bool {
        self.0.disconnected.is_cancelled()
    }

    /// Get positive SDK collection evidence, independently of a transport failure fence.
    pub(crate) fn is_collected(&self) -> bool {
        self.0.stopped.load(Ordering::Acquire)
    }

    /// Publish successful SDK collection without inventing observation loss.
    pub(crate) fn mark_stopped(&self) {
        self.0.stopped.store(true, Ordering::Release);
    }

    /// Reject work on a disconnected or collected transport.
    pub(crate) fn ensure_healthy(&self) -> Result<(), ProviderError> {
        if self.disconnected() {
            return Err(ProviderError::Execution(ExecutionError::EventStreamClosed));
        }
        if self.is_collected() {
            return Err(native_failure(
                forge_provider_api::error::ProviderOperation::TurnStart,
                forge_provider_api::error::ProviderErrorKind::SessionMissing,
            ));
        }
        Ok(())
    }
}

fn native_failure(
    operation: forge_provider_api::error::ProviderOperation,
    kind: forge_provider_api::error::ProviderErrorKind,
) -> ProviderError {
    ProviderError::from(forge_provider_api::error::ProviderOperationError::new(
        operation, kind,
    ))
}
