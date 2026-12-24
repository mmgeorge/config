//! Route native events and host updates under the thread and turn that produced them.
use crate::session::provider::ThreadScope;

use super::{EventScope, InvocationScope, ProviderEvent};
use forge_exchange::input::InputRoute;
pub use forge_provider_api::events::EventSendError;

use std::sync::{Arc, Mutex};
pub use super::host_event::HostEvent;

/// The binding and stream position to acknowledge after consuming a native event.
#[derive(Clone, Debug, serde::Deserialize, serde::Serialize)]
pub struct NativeEventSource {
    pub binding_id: forge_provider_api::BindingId,
    pub sequence: forge_provider_api::EventSequence,
}

/// A provider event or a local update to the same turn.
#[derive(Clone, Debug, serde::Deserialize, serde::Serialize)]
pub enum HarnessEvent {
    /// A provider event with its position in the native stream.
    Native {
        source: NativeEventSource,
        scope: EventScope,
        event: Box<ProviderEvent>,
    },
    /// An update from a host tool or permission request.
    Host { scope: EventScope, event: HostEvent },
}
impl HarnessEvent {
    /// Get the scope resolved before the event was queued.
    pub fn scope(&self) -> &EventScope {
        match self {
            Self::Native { scope, .. } | Self::Host { scope, .. } => scope,
        }
    }

    /// Resolve the original invocation and provider turn for a content update.
    pub(crate) fn turn(&self) -> Option<forge_provider_api::TurnAddress> {
        let (thread_id, turn_id) = match self {
            Self::Native { event, .. } => match event.as_ref() {
                ProviderEvent::Turn { thread_id, turn_id, .. }
                | ProviderEvent::Item { thread_id, turn_id, .. } => (thread_id, turn_id),
                ProviderEvent::Agent {
                    event: forge_provider_api::AgentEvent::Interaction(interaction), ..
                } => (&interaction.thread_id, &interaction.turn_id),
                _ => return None,
            },
            Self::Host { event: HostEvent::SkillRead { thread_id, turn_id, .. }, .. } => {
                (thread_id, turn_id)
            }
            Self::Host { .. } => return None,
        };
        Some(forge_provider_api::TurnAddress {
            scope: self.scope().invocation()?.clone(),
            thread_id: thread_id.clone(),
            turn_id: turn_id.clone(),
        })
    }

    /// Get the native observation timestamp where the event supplies one.
    pub fn event_time_ms(&self, fallback: i64) -> i64 {
        match self {
            Self::Native { event, .. } => event.event_time_ms(fallback),
            Self::Host { .. } => fallback,
        }
    }
}

/// Carry scoped provider activity to the session.
#[derive(Clone, Debug)]
pub(crate) enum QueueItem {
    /// Apply native or host activity through its canonical reducer.
    Event(HarnessEvent),
    /// A child's file change that must survive the foreground turn ending.
    HostFileChange {
        binding_id: forge_provider_api::BindingId,
        scope: InvocationScope,
        change: crate::session::tools::lsp::HostFileChange,
    },
    /// Record input accepted by the provider under its original exchange.
    InputAccepted(AcceptedInput),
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

    pub(crate) fn invocation(&self) -> Option<&InvocationScope> {
        match self {
            Self::Event(event) => event.scope().invocation(),
            Self::InputAccepted(input) => Some(&input.scope),
            Self::HostFileChange { scope, .. } => Some(scope),
        }
    }
}

/// Input accepted by the provider for a particular invocation.
#[derive(Clone, Debug)]
pub(crate) struct AcceptedInput {
    pub(crate) scope: InvocationScope,
    pub(crate) receipt: std::sync::Arc<super::submission::Submission>,
    pub(crate) text: String,
    pub(crate) route: InputRoute,
}

pub(super) type EventSender =
    tokio::sync::mpsc::UnboundedSender<Result<QueueItem, EventSendError>>;

struct EventChannel {
    sender: Option<EventSender>,
    failure: Option<EventSendError>,
}

/// Publish events for one binding or turn. All clones share the same close and failure state.
#[derive(Clone)]
pub struct HarnessEventSink {
    scope: EventScope,
    delegation: Option<InvocationScope>,
    channel: Arc<Mutex<EventChannel>>,
}

impl HarnessEventSink {
    pub(super) fn new(scope: EventScope, sender: EventSender) -> Self {
        Self {
            scope,
            delegation: None,
            channel: Arc::new(Mutex::new(EventChannel { sender: Some(sender), failure: None })),
        }
    }

    /// Get the binding or turn for this sink.
    pub fn scope(&self) -> &EventScope {
        &self.scope
    }
    /// Keep directory permissions anchored to the root while publishing under
    /// the registered child turn that actually requested approval.
    pub(crate) fn child_event_sink(
        &self,
        association: &super::ChildAgentBinding,
    ) -> Result<Self, EventSendError> {
        let child = association.turn();
        let parent = self
            .scope
            .invocation()
            .ok_or_else(|| self.mismatch(child.clone().into()))?;
        if !parent.thread().is_root()
            || parent.thread().session_id() != child.thread().session_id()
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
        self.send(QueueItem::HostFileChange {
            binding_id,
            scope: change.scope.clone(),
            change,
        }).map_err(|_| super::ProviderError::Execution(
            forge_provider_api::ExecutionError::ownership_conflict(),
        ))
    }
    /// Get the invocation without inventing one for binding metadata.
    pub fn invocation_scope(&self) -> Result<&InvocationScope, super::ProviderError> {
        self.scope.invocation().ok_or_else(|| {
            super::ProviderError::from(forge_provider_api::ProviderOperationError::new(
                forge_provider_api::ProviderOperation::TurnStart,
                forge_provider_api::ProviderErrorKind::WrongInvocation,
            ))
        })
    }
    /// Select a turn on the same thread as this binding.
    pub fn bind_scope(&self, scope: EventScope) -> Result<Self, EventSendError> {
        if !matches!(self.scope, EventScope::Binding { .. }) || self.scope.thread_id() != scope.thread_id()
        {
            return Err(self.mismatch(scope));
        }
        Ok(self.scoped(scope))
    }
    /// Restrict binding authority to one admitted invocation.
    pub fn invocation_sink(&self, scope: &InvocationScope) -> Result<Self, EventSendError> {
        self.bind_scope(scope.clone().into())
    }
    /// Route a fresh admitted retry within the same exchange without changing the old capability.
    pub fn successor_invocation_sink(
        &self,
        invocation: &InvocationScope,
    ) -> Result<Self, EventSendError> {
        let original = self
            .scope
            .invocation()
            .ok_or_else(|| self.mismatch(invocation.clone().into()))?;
        if original.thread_id() != invocation.thread_id()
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
            channel: self.channel.clone(),
        }
    }
    /// Retain the first channel failure for every publisher and wake the receiver.
    pub(super) fn fail(&self, error: EventSendError) {
        let mut channel = self.channel.lock().unwrap_or_else(std::sync::PoisonError::into_inner);
        if channel.failure.is_none() && let Some(sender) = &channel.sender {
            let _ = sender.send(Err(error.clone()));
            channel.failure = Some(error);
        }
    }

    /// Close all callback publishers after the invocation's tools finish.
    pub(super) fn close(&self) -> Result<(), EventSendError> {
        let mut channel = self.channel.lock().unwrap_or_else(std::sync::PoisonError::into_inner);
        channel.sender.take();
        match &channel.failure {
            Some(error) => Err(error.clone()),
            None => Ok(()),
        }
    }

    pub(super) fn validate_scope(&self, observation: &QueueItem) -> Result<(), EventSendError> {
        let same_scope = match observation {
            QueueItem::Event(event) => event.scope() == &self.scope,
            QueueItem::HostFileChange { scope, .. } | QueueItem::InputAccepted(AcceptedInput { scope, .. }) => {
                self.scope.invocation() == Some(scope)
            }
        };
        if !same_scope {
            let received = match observation {
                QueueItem::Event(event) => event.scope().clone(),
                QueueItem::InputAccepted(input) => input.scope.clone().into(),
                QueueItem::HostFileChange { scope, .. } => scope.clone().into(),
            };
            return Err(self.mismatch(received));
        }
        Ok(())
    }

    /// Publish tool and approval updates under the bound turn's scope.
    pub fn send_host(&self, event: HostEvent) -> Result<(), EventSendError> {
        self.send(QueueItem::Event(HarnessEvent::Host {
            scope: self.scope.clone(),
            event,
        }))
    }

    pub(super) fn send_acceptance(&self, input: AcceptedInput) -> Result<(), EventSendError> {
        self.send(QueueItem::InputAccepted(input))
    }

    fn send(&self, item: QueueItem) -> Result<(), EventSendError> {
        self.validate_scope(&item)?;
        match self.send_scoped(item)? {
            Some(_) => Err(EventSendError::Closed),
            None => Ok(()),
        }
    }

    /// Send a scope-checked item. Recover the item for the idle queue if the turn closed.
    pub(super) fn send_scoped(&self, item: QueueItem) -> Result<Option<QueueItem>, EventSendError> {
        let mut channel = self.channel.lock().unwrap_or_else(std::sync::PoisonError::into_inner);
        let Some(sender) = &channel.sender else {
            return Ok(Some(item));
        };
        // A committed file change still has to reach the session after a stream failure.
        if !matches!(item, QueueItem::HostFileChange { .. })
            && let Some(error) = &channel.failure
        {
            return Err(error.clone());
        }
        if let Err(error) = sender.send(Ok(item)) {
            channel.sender = None;
            channel.failure.get_or_insert(EventSendError::Closed);
            return error.0.map(Some);
        }
        Ok(None)
    }

    fn mismatch(&self, received: EventScope) -> EventSendError {
        EventSendError::OwnershipMismatch {
            expected: Box::new(self.scope.clone()),
            received: Box::new(received),
        }
    }
}

/// Read a provider thread or foreground turn's events in order.
pub struct HarnessEventStream {
    receiver: tokio::sync::mpsc::UnboundedReceiver<Result<QueueItem, EventSendError>>,
}
impl HarnessEventStream {
    /// Release publishers waiting for events the thread can no longer consume.
    pub(super) fn close(&mut self) {
        self.receiver.close();
    }

    /// Count the events already queued when publishers finish.
    pub(super) fn queued(&self) -> usize {
        self.receiver.len()
    }

    /// Drain the accepted prefix on disconnect, including any queued stream errors.
    pub(super) fn try_queued(&mut self) -> Option<Result<QueueItem, EventSendError>> {
        self.receiver.try_recv().ok()
    }

    /// Receive the next event in order.
    pub(crate) async fn recv(&mut self) -> Result<Option<QueueItem>, EventSendError> {
        self.receiver.recv().await.transpose()
    }
    /// Drain one available publication.
    pub(crate) fn try_recv(&mut self) -> Result<QueueItem, EventSendError> {
        self.receiver.try_recv().map_err(|error| match error {
            tokio::sync::mpsc::error::TryRecvError::Empty => EventSendError::Empty,
            tokio::sync::mpsc::error::TryRecvError::Disconnected => EventSendError::Closed,
        })?
    }
    /// Distinguish an empty queue from a send failure.
    pub(crate) fn try_next(&mut self) -> Result<Option<QueueItem>, EventSendError> {
        match self.try_recv() {
            Ok(event) => Ok(Some(event)),
            Err(EventSendError::Empty | EventSendError::Closed) => Ok(None),
            Err(error) => Err(error),
        }
    }
}
pub(super) fn event_stream() -> (EventSender, HarnessEventStream) {
    let (sender, receiver) = tokio::sync::mpsc::unbounded_channel();
    (sender, HarnessEventStream { receiver })
}

/// Create a foreground event stream for a binding or turn.
pub fn channel(scope: impl Into<EventScope>) -> (HarnessEventSink, HarnessEventStream) {
    let (sender, stream) = event_stream();
    (HarnessEventSink::new(scope.into(), sender), stream)
}
