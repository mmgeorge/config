//! Host publications retain their resolved owner independently of native transport.
use crate::session::provider::ScopeOwner;

use super::{EventScope, InvocationScope, ProviderEvent};
use forge_exchange::input::InputRoute;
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

/// Deliver original-owner activity or an actually committed input receipt to the session owner.
#[derive(Clone, Debug)]
pub(crate) enum QueueItem {
    /// Apply native or host activity through its canonical reducer.
    Event(HarnessEvent),
    /// Persist a committed physical child effect independently of native or foreground lifetimes.
    HostFileChange {
        binding_id: forge_provider_api::BindingId,
        scope: InvocationScope,
        change: crate::session::tools::lsp::HostFileChange,
    },
    /// Apply input presentation only after the original provider acceptance succeeded.
    InputAcceptance {
        scope: InvocationScope,
        receipt: std::sync::Arc<super::submission::Submission>,
        presentation: InputPresentation,
    },
}
impl QueueItem {
    /// Append `following` to this observation when both are adjacent output for one native item.
    ///
    /// Output deltas queue faster than the owner publishes them while a publication is in
    /// flight. Merging neighbours there keeps the owner's work proportional to the publication
    /// rate. The merged observation takes the later publication position.
    pub fn coalesce_output(&mut self, following: &QueueItem) -> bool {
        let (
            Self::Event(HarnessEvent::Native {
                source,
                scope,
                event,
            }),
            Self::Event(HarnessEvent::Native {
                source: following_source,
                scope: following_scope,
                event: following_event,
            }),
        ) = (self, following)
        else {
            return false;
        };
        if source.binding_id != following_source.binding_id
            || scope != following_scope
            || !event.coalesce_output(following_event)
        {
            return false;
        }
        source.sequence = following_source.sequence;
        true
    }

    /// Queue `observation`, merging it into the last queued output delta where it continues it.
    pub fn retain_in(queue: &mut std::collections::VecDeque<Self>, observation: Self) {
        if queue
            .back_mut()
            .is_some_and(|last| last.coalesce_output(&observation))
        {
            return;
        }
        queue.push_back(observation);
    }

    /// Get the immutable owner captured before input dispatch or event publication.
    pub fn scope(&self) -> EventScope {
        match self {
            Self::Event(event) => event.scope().clone(),
            Self::InputAcceptance { scope, .. } | Self::HostFileChange { scope, .. } => {
                scope.clone().into()
            }
        }
    }
}

/// Preserve the user-visible role of an accepted input independently of provider notifications.
#[derive(Clone, Debug)]
pub(crate) enum InputPresentation {
    /// Append typed input delivered to the original active exchange.
    Message {
        turn: forge_provider_api::forge::TurnInput,
        text: String,
        delivery: InputRoute,
    },
    /// Append the accepted workflow entry and its original instruction.
    TaskStarted {
        start: crate::session::TaskStart,
        prompt: String,
    },
}

/// Carry native sequence evidence separately from host-generated publications.
#[derive(Debug)]
pub(crate) struct ProviderObservation {
    pub(crate) event: QueueItem,
    pub(crate) native: Option<(
        forge_provider_api::BindingId,
        forge_provider_api::EventSequence,
    )>,
}

impl ProviderObservation {
    /// Wrap a host publication without assigning a native stream position.
    pub(crate) fn host(event: HarnessEvent) -> Self {
        Self {
            event: QueueItem::Event(event),
            native: None,
        }
    }
}

/// Publish host events under one immutable scope capability.
#[derive(Clone)]
pub struct HarnessEventSink {
    scope: EventScope,
    delegation: Option<InvocationScope>,
    sender: tokio::sync::mpsc::UnboundedSender<Result<QueueItem, EventDeliveryError>>,
    observers: Vec<std::sync::Arc<dyn EventObserver>>,
    failure: std::sync::Arc<std::sync::Mutex<Option<EventDeliveryError>>>,
}
/// Keep an observation available for idle delivery when its foreground delivery closes.
pub(super) enum ObservationDeliveryError {
    /// Original observation that never entered the foreground channel.
    Closed(Box<QueueItem>),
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
        let parent = self
            .scope
            .invocation()
            .ok_or_else(|| self.mismatch(child.clone().into()))?;
        if !parent.owner().is_root()
            || parent.owner().session_id() != child.owner().session_id()
            || parent.exchange_id != child.exchange_id
        {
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
        change: crate::session::tools::lsp::HostFileChange,
    ) -> Result<(), super::ProviderError> {
        self.try_send_observation(QueueItem::HostFileChange {
            binding_id,
            scope: change.scope.clone(),
            change,
        }).map_err(|_| super::ProviderError::Execution(
            forge_provider_api::ExecutionFault::ownership_conflict(),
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
        self.try_send_observation(QueueItem::Event(event))
            .map_err(EventDeliveryError::from)
    }

    /// Publish a validated observation and preserve it if the sink closes before admission.
    pub(super) fn try_send_observation(
        &self,
        observation: QueueItem,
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

    fn validate_observation(&self, observation: &QueueItem) -> Result<(), EventDeliveryError> {
        let same_scope = match observation {
            QueueItem::Event(event) => event.scope() == &self.scope,
            QueueItem::HostFileChange { scope, .. } | QueueItem::InputAcceptance { scope, .. } => {
                self.scope.invocation() == Some(scope)
            }
        };
        if !same_scope {
            return Err(self.mismatch(observation.scope()));
        }
        // Committed file effects still reach their binding after an earlier stream failure.
        if matches!(observation, QueueItem::HostFileChange { .. }) {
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
        if let QueueItem::Event(event) = observation {
            for observer in &self.observers {
                observer.before_delivery(event)?;
            }
        }
        Ok(())
    }
    /// Publish durable native acceptance directly to the session input owner.
    pub(crate) fn send_acceptance(
        &self,
        scope: InvocationScope,
        receipt: std::sync::Arc<super::submission::Submission>,
        presentation: InputPresentation,
    ) -> Result<(), EventDeliveryError> {
        self.try_send_observation(QueueItem::InputAcceptance {
            scope,
            receipt,
            presentation,
        })
        .map_err(EventDeliveryError::from)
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
    receiver: tokio::sync::mpsc::UnboundedReceiver<Result<QueueItem, EventDeliveryError>>,
}
impl HarnessEventStream {
    /// Receive the next original-owner publication.
    pub(crate) async fn recv(&mut self) -> Result<Option<QueueItem>, EventDeliveryError> {
        self.receiver.recv().await.transpose()
    }
    /// Drain one available publication.
    pub(crate) fn try_recv(&mut self) -> Result<QueueItem, EventDeliveryError> {
        self.receiver.try_recv().map_err(|error| match error {
            tokio::sync::mpsc::error::TryRecvError::Empty => EventDeliveryError::Empty,
            tokio::sync::mpsc::error::TryRecvError::Disconnected => EventDeliveryError::Closed,
        })?
    }
    /// Distinguish no available publication from a delivery failure.
    pub(crate) fn try_next(&mut self) -> Result<Option<QueueItem>, EventDeliveryError> {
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
