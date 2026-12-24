//! Track whether the session may start provider work or must finish stopping first.

use super::*;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(super) enum ProviderState {
    /// Execution may start.
    Ready,
    /// A stop is collecting native and host work; execution reopens when it proves the provider
    /// idle, or the provider restarts when it cannot.
    Stopping,
    /// Explicit Stop committed. The retired provider still owns cleanup and replacement.
    Retiring,
    /// The provider is restarting after a failure left its state unknown.
    Restarting,
    /// Storage or provider restart failed. The session must be reopened.
    Failed,
}

impl SessionLoop {
    /// Pause execution admission while a stop collects its work.
    ///
    /// Only a ready owner starts stopping: a restart already holds admission, and a failed owner
    /// never reopens.
    pub(super) fn begin_stop(&mut self, services: &SessionServices) {
        services.provider_slot.pause();
        if self.provider_state == ProviderState::Ready {
            self.provider_state = ProviderState::Stopping;
        }
    }

    /// Fence execution after Stop without keeping the retired work visible as busy.
    pub(super) fn retire_provider(&mut self, services: &SessionServices) {
        services.provider_slot.pause();
        self.provider_state = ProviderState::Retiring;
    }

    /// Pause execution admission while the provider restarts.
    pub(super) fn begin_restart(&mut self, services: &SessionServices) {
        services.provider_slot.pause();
        if !matches!(
            self.provider_state,
            ProviderState::Failed | ProviderState::Retiring
        ) {
            self.provider_state = ProviderState::Restarting;
        }
    }

    /// Resume execution after a stop proved the provider idle or a restart succeeded.
    pub(super) fn resume_provider(&mut self, services: &SessionServices) {
        if self.provider_state == ProviderState::Failed {
            return;
        }
        self.provider_state = ProviderState::Ready;
        services.provider_slot.resume();
        services.observer.input.changed.notify_one();
    }

    /// Close execution for the session's lifetime.
    pub(super) fn fail_session(&mut self, services: &SessionServices) {
        services.provider_slot.close();
        self.provider_state = ProviderState::Failed;
        self.failure_reason
            .get_or_insert_with(|| "Session execution failed. Select the session in /sessions and press Enter to reopen it.".into());
    }

    /// Preserve the first startup failure for UI status and rejected commands.
    pub(super) fn fail_startup(
        &mut self,
        services: &SessionServices,
        stage: &str,
        error: &crate::error::HarnessError,
    ) {
        let reason = format!("{stage}: {}", error.display_message());
        if self.failure_reason.is_none() {
            self.failure_reason = Some(reason);
        }
        self.fail_session(services);
    }
}
