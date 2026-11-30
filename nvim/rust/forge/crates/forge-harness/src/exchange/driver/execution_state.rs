//! Own the driver's execution state and the shared admission fence that mirrors it.

use super::*;

/// Record whether the owner may start provider execution.
///
/// Only the transition methods on `ExchangeDriver` change this state, and each one updates
/// `OwnerServices::execution` in the same call, so the owner's state and the admission fence that
/// other session components read can never disagree.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(super) enum ExecutionState {
    /// Execution may start.
    Ready,
    /// A stop is collecting native and host work; execution reopens when it proves the provider
    /// idle, or the provider restarts when it cannot.
    Stopping,
    /// Explicit Stop committed. The retired provider still owns cleanup and replacement.
    Retiring,
    /// The provider is restarting after a failure left its state unknown.
    Restarting,
    /// A restart or owner storage failed; execution never reopens for this session.
    Failed,
}

impl ExchangeDriver {
    /// Pause execution admission while a stop collects its work.
    ///
    /// Only a ready owner starts stopping: a restart already holds admission, and a failed owner
    /// never reopens.
    pub(super) fn execution_stop_begin(&mut self, services: &OwnerServices) {
        services.execution.fence_collection_pending();
        if self.execution_state == ExecutionState::Ready {
            self.execution_state = ExecutionState::Stopping;
        }
    }

    /// Fence execution after Stop without keeping the retired work visible as busy.
    pub(super) fn execution_retire(&mut self, services: &OwnerServices) {
        services.execution.fence_collection_pending();
        self.execution_state = ExecutionState::Retiring;
    }

    /// Pause execution admission while the provider restarts.
    pub(super) fn execution_restart_begin(&mut self, services: &OwnerServices) {
        services.execution.fence_collection_pending();
        if !matches!(
            self.execution_state,
            ExecutionState::Failed | ExecutionState::Retiring
        ) {
            self.execution_state = ExecutionState::Restarting;
        }
    }

    /// Resume execution after a stop proved the provider idle or a restart succeeded.
    pub(super) fn execution_reopen(&mut self, services: &OwnerServices) {
        if self.execution_state == ExecutionState::Failed {
            return;
        }
        self.execution_state = ExecutionState::Ready;
        services.execution.lift_collection_pending();
        services.input.changed.notify_one();
    }

    /// Close execution for the session's lifetime.
    pub(super) fn execution_fail(&mut self, services: &OwnerServices) {
        services.execution.close();
        self.execution_state = ExecutionState::Failed;
        self.failure_reason
            .get_or_insert_with(|| "Session execution failed. Select the session in /sessions and press Enter to reopen it.".into());
    }

    /// Preserve the first startup failure for UI status and rejected commands.
    pub(super) fn startup_fail(
        &mut self,
        services: &OwnerServices,
        stage: &str,
        error: &anyhow::Error,
    ) {
        let reason = format!("{stage}: {}", crate::storage::error_message(error));
        tracing::error!(session_id = services.observer.session_id(), %reason, "Harness session startup failed");
        if self.failure_reason.is_none() {
            self.failure_reason = Some(reason);
        }
        self.execution_fail(services);
    }
}
