//! Track whether the session's provider can take work, and restart it after a failure.

use super::RunningInput;
use crate::session::{
    provider::{recovery::ProviderRecovery, threads::EventQueue},
    services::SessionServices,
};
use std::sync::Arc;

/// The session's provider connection, from ready through Stop, restart or failure.
#[derive(Default)]
pub(super) struct ProviderConnection {
    pub(super) state: ProviderState,
    /// Replacement work for the selected provider binding.
    pub(super) restart: ProviderRecovery,
    /// Failed work whose provider restart has not succeeded yet.
    pub(super) failed_work: Option<FailedWork>,
    /// Closed or failed event queue that the session has finished reading.
    pub(super) finished_events: Option<Arc<EventQueue>>,
}

impl ProviderConnection {
    /// Get the current event queue unless the session has finished reading it.
    pub(super) fn unread_events(&self, services: &SessionServices) -> Option<Arc<EventQueue>> {
        let events = services.provider_events.current();
        let finished = self
            .finished_events
            .as_ref()
            .is_some_and(|finished| Arc::ptr_eq(finished, &events));
        (!finished).then_some(events)
    }

    /// Pause execution admission while a stop collects its work.
    ///
    /// A restart already holds admission, and a failed session stays closed.
    pub(super) fn begin_stop(&mut self, services: &SessionServices) {
        services.provider_slot.pause();
        if self.state == ProviderState::Ready {
            self.state = ProviderState::Stopping;
        }
    }

    /// Fence execution after Stop without keeping the retired work visible as busy.
    pub(super) fn retire(&mut self, services: &SessionServices) {
        services.provider_slot.pause();
        self.state = ProviderState::Retiring;
    }

    /// Pause execution admission while the provider restarts.
    pub(super) fn begin_restart(&mut self, services: &SessionServices) {
        services.provider_slot.pause();
        if !matches!(
            self.state,
            ProviderState::Failed(_) | ProviderState::Retiring
        ) {
            self.state = ProviderState::Restarting;
        }
    }

    /// Resume execution after a stop proved the provider idle or a restart succeeded.
    pub(super) fn resume(&mut self, services: &SessionServices) {
        if self.failed() {
            return;
        }
        self.state = ProviderState::Ready;
        services.provider_slot.resume();
        services.view.input.changed.notify_one();
    }

    /// Close execution for the session's lifetime. Keep the first reason.
    pub(super) fn fail(&mut self, services: &SessionServices, reason: impl Into<String>) {
        services.provider_slot.close();
        if !self.failed() {
            self.state = ProviderState::Failed(reason.into());
        }
    }

    pub(super) fn ready(&self) -> bool {
        self.state == ProviderState::Ready
    }

    pub(super) fn failed(&self) -> bool {
        self.failure_reason().is_some()
    }

    pub(super) fn failure_reason(&self) -> Option<&str> {
        match &self.state {
            ProviderState::Failed(reason) => Some(reason),
            ProviderState::Ready
            | ProviderState::Stopping
            | ProviderState::Retiring
            | ProviderState::Restarting => None,
        }
    }

    /// Keep a failed turn's native handles, and report whether queued turns just lost admission.
    pub(super) fn retain_failed_work(&mut self, failed: FailedWork) -> bool {
        let reject_waiters = !matches!(failed, FailedWork::StreamClosed)
            && matches!(self.failed_work, None | Some(FailedWork::StreamClosed));
        let adds_handles = matches!(self.failed_work, Some(FailedWork::Unknown))
            && matches!(failed, FailedWork::Turn(_));
        if self.failed_work.is_none() || reject_waiters || adds_handles {
            self.failed_work = Some(failed);
        }
        reject_waiters
    }
}

#[derive(Debug, Default, PartialEq, Eq)]
pub(super) enum ProviderState {
    /// Execution may start.
    #[default]
    Ready,
    /// A stop is collecting native and host work; execution reopens when it proves the provider
    /// idle, or the provider restarts when it cannot.
    Stopping,
    /// Explicit Stop committed. The retired provider still owns cleanup and replacement.
    Retiring,
    /// The provider is restarting after a failure left its state unknown.
    Restarting,
    /// Storage or provider restart failed. The session must be reopened.
    Failed(String),
}

/// Record work whose failure left provider state unknown, while the restart that replaces its
/// provider generation runs.
pub(super) enum FailedWork {
    /// An idle stream closed without invalidating any queued prompt.
    StreamClosed,
    /// A failed turn's collected input, kept so its native handles outlive the old generation.
    Turn(Box<RunningInput>),
    /// A stop that could not prove the provider idle, or a collection task that ended without
    /// reporting its result.
    Unknown,
}
