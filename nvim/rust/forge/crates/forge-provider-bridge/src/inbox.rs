//! Track native availability and session loss in accepted inbox order.
use forge_provider_api::{
    BindingId, EventSequence, ProviderError, ProviderEvent, lifecycle::ObservationFailure,
};
use std::sync::{
    Mutex,
    atomic::{AtomicBool, Ordering},
};

/// Identify deliberate resource retirement without claiming native execution success.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum OwnerCloseReason {
    Shutdown,
}

/// Distinguish explicitly collected owners from a native observation failure.
#[derive(Clone, Debug)]
pub enum ObservationEnd {
    Collected {
        reason: OwnerCloseReason,
    },
    Lost {
        failure: forge_provider_api::lifecycle::ObservationFailure,
    },
}

/// Capture an actual source boundary that may release a deferred configuration intent.
#[derive(Clone, Debug, Eq, PartialEq)]
pub enum NativeAvailabilityReceipt {
    TurnCollected {
        binding_id: forge_provider_api::BindingId,
        sequence: forge_provider_api::EventSequence,
    },
    AgentEnded {
        binding_id: forge_provider_api::BindingId,
        sequence: forge_provider_api::EventSequence,
    },
    BindingRetired(forge_provider_api::BindingId),
}

/// Retain availability and the first terminal failure through the last accepted observation.
#[derive(Default)]
pub struct InboxReceipts {
    failure_reported: AtomicBool,
    failure: Mutex<Option<forge_provider_api::lifecycle::ObservationFailure>>,
    collected: Mutex<Option<OwnerCloseReason>>,
    retired_binding: Mutex<Option<forge_provider_api::BindingId>>,
    availability: Mutex<Option<NativeAvailabilityReceipt>>,
}

/// Preserve native terminal evidence independently of an individual consumer.
impl InboxReceipts {
    /// Get terminal ownership evidence after the accepted event prefix has drained.
    pub fn end(&self) -> Option<ObservationEnd> {
        if let Some(failure) = self
            .failure
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .clone()
        {
            return Some(ObservationEnd::Lost { failure });
        }
        self.collected
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .map(|reason| ObservationEnd::Collected { reason })
    }

    /// Get the last accepted native availability boundary, without treating it as collection proof.
    pub fn configuration_availability(&self) -> Option<NativeAvailabilityReceipt> {
        self.availability
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .clone()
    }

    /// Retain only an actual closed binding generation without changing the original observation cause.
    pub fn record_retired_binding(
        &self,
        binding: forge_provider_api::BindingId,
    ) -> Result<(), ProviderError> {
        let mut retired = self.retired_binding.lock().map_err(|_| inbox_poisoned())?;
        if retired
            .as_ref()
            .is_some_and(|previous| previous != &binding)
        {
            return Err(ProviderError::Observation(
                forge_provider_api::lifecycle::ObservationFailure::ownership_conflict(),
            ));
        }
        *self
            .availability
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner) =
            Some(NativeAvailabilityReceipt::BindingRetired(binding.clone()));
        *retired = Some(binding);
        Ok(())
    }

    /// Record deliberate collection before the session closes its queue.
    pub fn collected(&self, reason: OwnerCloseReason) {
        *self
            .collected
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner) = Some(reason);
    }

    /// Record only the first observation failure.
    pub fn fail(&self, failure: ObservationFailure) {
        self.failure
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .get_or_insert(failure);
    }

    /// Get the first failure for a watchdog's cleanup report.
    pub fn failure(&self) -> Option<ObservationFailure> {
        self.failure
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .clone()
    }

    /// Report terminal loss after the closed generation's accepted prefix drains.
    pub fn report_failure(&self) -> Result<(), ProviderError> {
        if let Some(failure) = self.failure.lock().map_err(|_| inbox_poisoned())?.clone() {
            self.failure_reported.store(true, Ordering::Release);
            return Err(ProviderError::Observation(failure));
        }
        Ok(())
    }

    /// Check whether the previous generation has a terminal failure.
    pub fn failed(&self) -> Result<bool, ProviderError> {
        Ok(self.failure.lock().map_err(|_| inbox_poisoned())?.is_some())
    }

    /// Allow replacement only after a retained failure has reached the owner.
    pub fn failure_settled(&self) -> Result<bool, ProviderError> {
        Ok(!self.failed()? || self.failure_reported.load(Ordering::Acquire))
    }

    /// Record only accepted events that release deferred configuration.
    pub fn accept(&self, binding: &BindingId, sequence: EventSequence, event: &ProviderEvent) {
        let availability = match event {
            ProviderEvent::Turn {
                event: forge_provider_api::TurnEvent::Completed(_),
                ..
            } => NativeAvailabilityReceipt::TurnCollected {
                binding_id: binding.clone(),
                sequence,
            },
            ProviderEvent::Agent {
                event:
                    forge_provider_api::agent::AgentEvent::Lifecycle {
                        event: forge_provider_api::agent::AgentLifecycleEvent::Finished { .. },
                    },
                ..
            } => NativeAvailabilityReceipt::AgentEnded {
                binding_id: binding.clone(),
                sequence,
            },
            _ => return,
        };
        *self
            .availability
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner) = Some(availability);
    }
}

/// Preserve typed inbox synchronization failures at the engine boundary.
pub fn inbox_poisoned() -> ProviderError {
    ProviderError::failure(
        forge_provider_api::error::ProviderOperation::TurnStart,
        forge_provider_api::ProviderFailureKind::Runtime,
    )
}
