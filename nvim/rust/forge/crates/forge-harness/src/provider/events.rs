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
    sender: HostSender,
    observers: Vec<std::sync::Arc<dyn EventObserver>>,
    failure: std::sync::Arc<std::sync::Mutex<Option<EventDeliveryError>>>,
}
#[derive(Clone)]
enum HostSender {
    Channel(tokio::sync::mpsc::UnboundedSender<Result<OwnerObservation, EventDeliveryError>>),
    Binding(
        forge_provider_api::BindingId,
        tokio::sync::mpsc::UnboundedSender<
            Result<super::bridge::ProviderObservation, EventDeliveryError>,
        >,
    ),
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

impl HostSender {
    /// Forward owner observations through either the local channel or its original binding intake.
    fn send(
        &self,
        event: Result<OwnerObservation, EventDeliveryError>,
    ) -> Result<(), ObservationDeliveryError> {
        let unsent = match self {
            Self::Channel(sender) => sender.send(event).err().map(|error| error.0),
            Self::Binding(_, sender) => sender
                .send(event.map(|event| super::bridge::ProviderObservation {
                    event,
                    native: None,
                }))
                .err()
                .map(|error| error.0.map(|observation| observation.event)),
        };
        match unsent {
            Some(Ok(observation)) => Err(ObservationDeliveryError::Closed(Box::new(observation))),
            Some(Err(_)) => Err(ObservationDeliveryError::Rejected(
                EventDeliveryError::Closed,
            )),
            None => Ok(()),
        }
    }
}

impl HarnessEventSink {
    /// Get the original scope authorized by this capability.
    pub fn scope(&self) -> &EventScope {
        &self.scope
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
    /// Route registry-validated native child observations through their original owner scope.
    /// The binding consumer must validate the native source and relationship before calling.
    pub(super) fn registered_native_sink(
        &self,
        scope: &EventScope,
    ) -> Result<Self, EventDeliveryError> {
        if !matches!(self.scope, EventScope::Binding { .. })
            || self.scope.owner().session_id() != scope.owner().session_id()
        {
            return Err(self.mismatch(scope.clone()));
        }
        Ok(self.scoped(scope.clone()))
    }
    /// Route host child policy publications only under a registry-proven original child invocation.
    pub(super) fn registered_observed_sink(
        &self,
        association: &super::ObservedAgentAssociation,
    ) -> Result<Self, EventDeliveryError> {
        let scope = association
            .turn()
            .ok_or(EventDeliveryError::InvalidTransportData)?;
        if !matches!(self.scope, EventScope::Binding { .. })
            || self.scope.owner().session_id() != scope.owner().session_id()
        {
            return Err(self.mismatch(scope.clone().into()));
        }
        Ok(self.scoped(scope.clone().into()))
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
    /// Bind a child scope only after the bridge proves its original native registration and delegation.
    pub(super) fn observed_invocation_sink(
        &self,
        scope: &InvocationScope,
        binding: forge_provider_api::BindingId,
        sender: tokio::sync::mpsc::UnboundedSender<
            Result<super::bridge::ProviderObservation, EventDeliveryError>,
        >,
    ) -> Result<Self, EventDeliveryError> {
        let parent = self
            .invocation_scope()
            .map_err(|_| self.mismatch(scope.clone().into()))?;
        if parent.owner().session_id() != scope.owner().session_id()
            || parent.exchange_id != scope.exchange_id
        {
            return Err(self.mismatch(scope.clone().into()));
        }
        Ok(Self {
            scope: scope.clone().into(),
            sender: HostSender::Binding(binding, sender),
            observers: self.observers.clone(),
            failure: Default::default(),
        })
    }

    fn scoped(&self, scope: EventScope) -> Self {
        Self {
            scope,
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
            Ok(()) => self.sender.send(Ok(observation)),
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
    /// Publish a committed physical change under its checked original child generation.
    pub(crate) fn send_host_file_change(
        &self,
        change: crate::tools::lsp::HostFileChange,
    ) -> Result<(), EventDeliveryError> {
        let HostSender::Binding(binding_id, _) = &self.sender else {
            return Err(EventDeliveryError::Closed);
        };
        let scope = self.scope.invocation().ok_or(EventDeliveryError::Closed)?;
        if &change.scope != scope {
            return Err(self.mismatch(change.scope.clone().into()));
        }
        self.sender
            .send(Ok(OwnerObservation::HostFileChange {
                scope: scope.clone(),
                binding_id: binding_id.clone(),
                change,
            }))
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
            sender: HostSender::Channel(sender),
            observers: Vec::new(),
            failure: Default::default(),
        },
        HarnessEventStream { receiver },
    )
}
