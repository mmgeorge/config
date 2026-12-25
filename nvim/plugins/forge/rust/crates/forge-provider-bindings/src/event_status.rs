//! Track when the provider becomes available and why its event stream ends.
use forge_provider_api::{
    BindingId, EventSequence, ProviderError, ProviderEvent, lifecycle::ExecutionError,
};
use std::sync::{Mutex, MutexGuard, PoisonError};

/// Distinguish a deliberate close from a lost event stream.
#[derive(Clone, Debug)]
pub enum EventStreamEnd {
    Closed,
    Lost {
        failure: ExecutionError,
    },
}

/// Capture an actual source boundary that may release a deferred configuration intent.
#[derive(Clone, Debug, Eq, PartialEq)]
pub enum NativeAvailability {
    TurnCollected {
        binding_id: BindingId,
        sequence: EventSequence,
    },
    AgentEnded {
        binding_id: BindingId,
        sequence: EventSequence,
    },
    BindingRetired(BindingId),
}

#[derive(Default)]
pub struct BindingEventStatus {
    state: Mutex<EventState>,
}

#[derive(Default)]
struct EventState {
    end: Option<EventStreamEnd>,
    failure_reported: bool,
    retired_binding: Option<BindingId>,
    availability: Option<NativeAvailability>,
}

impl BindingEventStatus {
    /// Get the cause of the end of the event stream.
    pub fn end(&self) -> Option<EventStreamEnd> {
        self.state().end.clone()
    }

    /// Get the latest event that can release deferred configuration.
    pub fn configuration_availability(&self) -> Option<NativeAvailability> {
        self.state().availability.clone()
    }

    /// Record which binding closed while preserving any event stream failure.
    pub fn record_retired_binding(&self, binding: BindingId) -> Result<(), ProviderError> {
        let mut state = self.state.lock().map_err(|_| event_queue_poisoned())?;
        if state
            .retired_binding
            .as_ref()
            .is_some_and(|previous| previous != &binding)
        {
            return Err(ProviderError::Execution(ExecutionError::ownership_conflict()));
        }
        state.availability = Some(NativeAvailability::BindingRetired(binding.clone()));
        state.retired_binding = Some(binding);
        Ok(())
    }

    /// Mark an explicit close and preserve any earlier failure.
    pub fn closed(&self) {
        self.state().end.get_or_insert(EventStreamEnd::Closed);
    }

    /// Keep the first failure, even when the stream was closed deliberately.
    pub fn fail(&self, failure: ExecutionError) {
        let mut state = self.state();
        if !matches!(state.end, Some(EventStreamEnd::Lost { .. })) {
            state.end = Some(EventStreamEnd::Lost { failure });
        }
    }

    /// Get the first failure for cleanup reporting.
    pub fn failure(&self) -> Option<ExecutionError> {
        match &self.state().end {
            Some(EventStreamEnd::Lost { failure }) => Some(failure.clone()),
            _ => None,
        }
    }

    /// Report the first failure after the accepted events drain.
    pub fn report_failure(&self) -> Result<(), ProviderError> {
        let mut state = self.state.lock().map_err(|_| event_queue_poisoned())?;
        let Some(EventStreamEnd::Lost { failure }) = &state.end else {
            return Ok(());
        };
        let failure = failure.clone();
        state.failure_reported = true;
        Err(ProviderError::Execution(failure))
    }

    /// Check whether the event stream failed.
    pub fn failed(&self) -> Result<bool, ProviderError> {
        let state = self.state.lock().map_err(|_| event_queue_poisoned())?;
        Ok(matches!(state.end, Some(EventStreamEnd::Lost { .. })))
    }

    /// Allow replacement after the caller has received any failure.
    pub fn failure_settled(&self) -> Result<bool, ProviderError> {
        let state = self.state.lock().map_err(|_| event_queue_poisoned())?;
        Ok(!matches!(state.end, Some(EventStreamEnd::Lost { .. })) || state.failure_reported)
    }

    /// Record only accepted events that release deferred configuration.
    pub fn accept(&self, binding: &BindingId, sequence: EventSequence, event: &ProviderEvent) {
        let availability = match event {
            ProviderEvent::Turn {
                event: forge_provider_api::TurnEvent::Completed(_),
                ..
            } => NativeAvailability::TurnCollected {
                binding_id: binding.clone(),
                sequence,
            },
            ProviderEvent::Agent {
                event:
                    forge_provider_api::agent::AgentEvent::Lifecycle {
                        event: forge_provider_api::agent::AgentLifecycleEvent::Finished { .. },
                    },
                ..
            } => NativeAvailability::AgentEnded {
                binding_id: binding.clone(),
                sequence,
            },
            _ => return,
        };
        self.state().availability = Some(availability);
    }

    fn state(&self) -> MutexGuard<'_, EventState> {
        self.state.lock().unwrap_or_else(PoisonError::into_inner)
    }
}

/// Report invalid event queue state to the provider caller.
pub fn event_queue_poisoned() -> ProviderError {
    ProviderError::failure(
        forge_provider_api::error::ProviderOperation::TurnStart,
        forge_provider_api::ProviderErrorKind::Runtime,
    )
}
