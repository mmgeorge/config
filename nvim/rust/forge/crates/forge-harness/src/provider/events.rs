//! Host publications retain their resolved owner independently of native transport.
use crate::provider::ScopeOwner;

use super::session_execution::{InputPresentation, OwnerObservation};
use super::{EventScope, InvocationScope, ProviderEvent};
pub use forge_provider_api::events::EventDeliveryError;

/// Observe host state and derive host effects without granting native publication authority.
pub trait EventObserver: Send + Sync {
    /// Observe a publication before the host delivery boundary.
    fn before_delivery(&self, _event: &HarnessEvent) -> Result<(), EventDeliveryError> {
        Ok(())
    }
    /// Derive host observations from an already validated original native observation.
    fn additional_events(
        &self,
        _scope: &EventScope,
        _event: &ProviderEvent,
    ) -> Result<Vec<HostEvent>, EventDeliveryError> {
        Ok(Vec::new())
    }
}
pub use super::host_event::HostEvent;

/// Preserve the exact native generation and ordered publication position through host fanout.
#[derive(Clone, Debug, serde::Deserialize, serde::Serialize)]
pub struct NativeEventSource {
    /// Identify the original connection generation.
    pub binding_id: forge_provider_api::BindingId,
    /// Preserve the original ordered publication position.
    pub sequence: forge_provider_api::EventSequence,
}

/// Carry either a native observation or a host-owned effect with its original scope.
#[derive(Clone, Debug, serde::Deserialize, serde::Serialize)]
pub enum HarnessEvent {
    /// Preserve an actual native observation and its validated original provenance.
    Native {
        source: NativeEventSource,
        scope: EventScope,
        event: Box<ProviderEvent>,
    },
    /// Publish an effect committed by its original host owner.
    Host { scope: EventScope, event: HostEvent },
}
impl HarnessEvent {
    /// Get the original owner resolved before this publication entered delivery.
    pub fn scope(&self) -> &EventScope {
        match self {
            Self::Native { scope, .. } | Self::Host { scope, .. } => scope,
        }
    }
    /// Get the native observation timestamp where the event supplies one.
    pub fn observed_at_ms(&self, fallback: i64) -> i64 {
        match self {
            Self::Native { event, .. } => event.observed_at_ms(fallback),
            Self::Host { .. } => fallback,
        }
    }
}

/// Publish host events under one immutable scope capability.
#[derive(Clone)]
pub struct HarnessEventSink {
    scope: EventScope,
    delegation: Option<InvocationScope>,
    sender: tokio::sync::mpsc::UnboundedSender<Result<OwnerObservation, EventDeliveryError>>,
    observers: Vec<std::sync::Arc<dyn EventObserver>>,
    failure: std::sync::Arc<std::sync::Mutex<Option<EventDeliveryError>>>,
}
/// Keep an observation available for idle delivery when its foreground delivery closes.
pub(super) enum ObservationDeliveryError {
    /// Original observation that never entered the foreground channel.
    Closed(Box<OwnerObservation>),
    /// Failure that disallows routing the observation to another sink.
    Rejected(EventDeliveryError),
}

impl From<ObservationDeliveryError> for EventDeliveryError {
    fn from(error: ObservationDeliveryError) -> Self {
        match error {
            ObservationDeliveryError::Closed(_) => Self::Closed,
            ObservationDeliveryError::Rejected(error) => error,
        }
    }
}

impl HarnessEventSink {
    /// Get the original scope authorized by this capability.
    pub fn scope(&self) -> &EventScope {
        &self.scope
    }
    /// Keep directory permissions anchored to the root while publishing under
    /// the registered child turn that actually requested approval.
    pub(crate) fn child_event_sink(
        &self,
        association: &super::ObservedAgentAssociation,
    ) -> Result<Self, EventDeliveryError> {
        let child = association.turn();
        let parent = self.scope.invocation().ok_or_else(|| self.mismatch(child.clone().into()))?;
        if !parent.owner().is_root() || parent.owner().session_id() != child.owner().session_id()
            || parent.exchange_id != child.exchange_id {
            return Err(self.mismatch(child.clone().into()));
        }
        let mut sink = self.scoped(child.clone().into());
        sink.delegation = Some(parent.clone());
        Ok(sink)
    }

    pub(crate) fn policy_scope(&self) -> Option<&InvocationScope> {
        self.delegation.as_ref().or_else(|| self.scope.invocation())
    }

    pub(crate) fn publish_child_change(
        &self,
        binding_id: forge_provider_api::BindingId,
        change: crate::tools::lsp::HostFileChange,
    ) -> Result<(), super::ProviderError> {
        self.try_send_observation(OwnerObservation::HostFileChange {
            binding_id,
            scope: change.scope.clone(),
            change,
        }).map_err(|_| super::ProviderError::Observation(
            forge_provider_api::ObservationFailure::ownership_conflict(),
        ))
    }
    /// Get the invocation without inventing one for binding metadata.
    pub fn invocation_scope(&self) -> Result<&InvocationScope, super::ProviderError> {
        self.scope.invocation().ok_or_else(|| {
            super::ProviderError::from(forge_provider_api::ProviderFailure::new(
                forge_provider_api::ProviderOperation::TurnStart,
                forge_provider_api::ProviderFailureKind::WrongInvocation,
            ))
        })
    }
    /// Restrict binding authority to a scope owned by the same conversation.
    pub fn bind_scope(&self, scope: EventScope) -> Result<Self, EventDeliveryError> {
        if !matches!(self.scope, EventScope::Binding { .. }) || self.scope.owner() != scope.owner()
        {
            return Err(self.mismatch(scope));
        }
        Ok(self.scoped(scope))
    }
    /// Restrict binding authority to one admitted invocation.
    pub fn invocation_sink(&self, scope: &InvocationScope) -> Result<Self, EventDeliveryError> {
        self.bind_scope(scope.clone().into())
    }
    /// Route a fresh admitted retry within the same exchange without changing the old capability.
    pub fn successor_invocation_sink(
        &self,
        invocation: &InvocationScope,
    ) -> Result<Self, EventDeliveryError> {
        let original = self
            .scope
            .invocation()
            .ok_or_else(|| self.mismatch(invocation.clone().into()))?;
        if original.owner() != invocation.owner()
            || original.exchange_id != invocation.exchange_id
            || original.turn_id == invocation.turn_id
        {
            return Err(self.mismatch(invocation.clone().into()));
        }
        Ok(self.scoped(invocation.clone().into()))
    }
    fn scoped(&self, scope: EventScope) -> Self {
        Self {
            scope,
            delegation: None,
            sender: self.sender.clone(),
            observers: self.observers.clone(),
            failure: self.failure.clone(),
        }
    }
    /// Attach a host-only observer to this capability.
    pub fn with_observer(mut self, observer: std::sync::Arc<dyn EventObserver>) -> Self {
        self.observers.push(observer);
        self
    }
    /// Retain the first channel failure for every publisher and wake the receiver.
    pub fn fail(&self, error: EventDeliveryError) {
        let mut failure = self
            .failure
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        if failure.is_none() {
            *failure = Some(error.clone());
            let _ = self.sender.send(Err(error));
        }
    }
    /// Publish only after validating the already resolved original owner.
    pub fn send(&self, event: HarnessEvent) -> Result<(), EventDeliveryError> {
        self.try_send_observation(OwnerObservation::Event(event))
            .map_err(EventDeliveryError::from)
    }

    /// Publish a validated observation and preserve it if the sink closes before admission.
    pub(super) fn try_send_observation(
        &self,
        observation: OwnerObservation,
    ) -> Result<(), ObservationDeliveryError> {
        match self.validate_observation(&observation) {
            Ok(()) => self
                .sender
                .send(Ok(observation))
                .map_err(|error| match error.0 {
                    Ok(observation) => ObservationDeliveryError::Closed(Box::new(observation)),
                    Err(error) => ObservationDeliveryError::Rejected(error),
                }),
            Err(EventDeliveryError::Closed) => {
                Err(ObservationDeliveryError::Closed(Box::new(observation)))
            }
            Err(error) => Err(ObservationDeliveryError::Rejected(error)),
        }
    }

    fn validate_observation(
        &self,
        observation: &OwnerObservation,
    ) -> Result<(), EventDeliveryError> {
        let same_scope = match observation {
            OwnerObservation::Event(event) => event.scope() == &self.scope,
            OwnerObservation::HostFileChange { scope, .. }
            | OwnerObservation::InputAcceptance { scope, .. } => {
                self.scope.invocation() == Some(scope)
            }
        };
        if !same_scope {
            return Err(self.mismatch(observation.scope()));
        }
        // Committed file effects still reach their binding after an earlier stream failure.
        if matches!(observation, OwnerObservation::HostFileChange { .. }) {
            return Ok(());
        }
        if let Some(error) = self
            .failure
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .clone()
        {
            return Err(error);
        }
        if let OwnerObservation::Event(event) = observation {
            for observer in &self.observers {
                observer.before_delivery(event)?;
            }
        }
        Ok(())
    }
    /// Publish a resolved event and retain the existing asynchronous call contract.
    pub async fn send_wait(&self, event: HarnessEvent) -> Result<(), EventDeliveryError> {
        self.send(event)
    }
    /// Preserve direct acceptance receipts while forwarding owner publications.
    pub async fn send_observation(
        &self,
        observation: OwnerObservation,
    ) -> Result<(), EventDeliveryError> {
        self.try_send_observation(observation)
            .map_err(EventDeliveryError::from)
    }
    /// Publish durable native acceptance directly to the session input owner.
    pub(crate) async fn send_acceptance(
        &self,
        scope: InvocationScope,
        receipt: std::sync::Arc<super::submission::Submission>,
        presentation: InputPresentation,
    ) -> Result<(), EventDeliveryError> {
        self.send_observation(OwnerObservation::InputAcceptance {
            scope,
            receipt,
            presentation,
        })
        .await
    }
    /// Publish a host effect under this capability's immutable owner.
    pub async fn send_host(&self, event: HostEvent) -> Result<(), EventDeliveryError> {
        self.send(HarnessEvent::Host {
            scope: self.scope.clone(),
            event,
        })
    }
    /// Reject a publication that crosses its admitted ownership boundary.
    fn mismatch(&self, received: EventScope) -> EventDeliveryError {
        EventDeliveryError::OwnershipMismatch {
            expected: Box::new(self.scope.clone()),
            received: Box::new(received),
        }
    }
}

/// Receive host publications without fabricating native stream positions.
pub struct HarnessEventStream {
    receiver: tokio::sync::mpsc::UnboundedReceiver<Result<OwnerObservation, EventDeliveryError>>,
}
impl HarnessEventStream {
    /// Receive the next original-owner publication.
    pub async fn recv(&mut self) -> Result<Option<OwnerObservation>, EventDeliveryError> {
        self.receiver.recv().await.transpose()
    }
    /// Drain one available publication.
    pub fn try_recv(&mut self) -> Result<OwnerObservation, EventDeliveryError> {
        self.receiver.try_recv().map_err(|error| match error {
            tokio::sync::mpsc::error::TryRecvError::Empty => EventDeliveryError::Empty,
            tokio::sync::mpsc::error::TryRecvError::Disconnected => EventDeliveryError::Closed,
        })?
    }
    /// Distinguish no available publication from a delivery failure.
    pub fn try_next(&mut self) -> Result<Option<OwnerObservation>, EventDeliveryError> {
        match self.try_recv() {
            Ok(event) => Ok(Some(event)),
            Err(EventDeliveryError::Empty | EventDeliveryError::Closed) => Ok(None),
            Err(error) => Err(error),
        }
    }
}
/// Create an owner-bound host channel independent of native transport generations.
pub fn channel(scope: impl Into<EventScope>) -> (HarnessEventSink, HarnessEventStream) {
    let (sender, receiver) = tokio::sync::mpsc::unbounded_channel();
    (
        HarnessEventSink {
            scope: scope.into(),
            delegation: None,
            sender,
            observers: Vec::new(),
            failure: Default::default(),
        },
        HarnessEventStream { receiver },
    )
}
