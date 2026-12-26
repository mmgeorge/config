use std::{
    collections::{HashMap, HashSet},
    fmt,
    sync::{Arc, LazyLock, Mutex, MutexGuard, PoisonError},
    time::Duration,
};

use tokio::sync::{
    Notify,
    mpsc::{self, UnboundedReceiver, UnboundedSender, error::TryRecvError},
    watch,
};

use super::{
    BindingId, BoundProviderEvent, EventScope, InvocationScope, ProviderError, ProviderEvent,
    TextUpdate,
};

/// Send and order events for one provider binding.
///
/// Each turn can claim one [`TurnPublisher`] to report its start and final result.
#[derive(Clone)]
pub struct ProviderEventSink {
    binding_id: BindingId,
    scope: EventScope,
    sender: UnboundedSender<Result<BoundProviderEvent, EventSendError>>,
    state: Arc<Mutex<StreamState>>,
}

/// Turn, item, and failure records shared by every handle on one event stream.
///
/// Senders hold this lock from validation through the channel send, so the channel receives
/// events in sequence order and nothing follows the first failure.
#[derive(Default)]
struct StreamState {
    published: crate::EventSequence,
    failure: Option<EventSendError>,
    claimed: HashSet<(crate::ThreadId, crate::TurnId)>,
    registered: HashMap<crate::TurnId, crate::TurnAddress>,
    started: HashSet<(crate::ThreadId, crate::TurnId)>,
    /// Either a native end or a published result closes a turn to turn-bound item updates.
    closed: HashSet<(crate::ThreadId, crate::TurnId)>,
    not_started: HashMap<crate::TurnId, ProviderError>,
    resolution_changed: Arc<Notify>,
    pending_models: HashMap<(crate::ThreadId, crate::TurnId), Vec<crate::ResolvedModel>>,
    items: HashMap<(crate::ThreadId, crate::TurnId, crate::ItemId), ItemState>,
}

/// Keep the item's kind and fingerprints until the binding closes. A provider can replay
/// the first or last event after a turn ends. Check that it matches without retaining its text.
#[derive(Clone, Debug, Eq, PartialEq)]
struct ItemState {
    kind: ItemKind,
    initial: ContentFingerprint,
    terminal_digest: Option<ContentFingerprint>,
    background: bool,
    executing: bool,
    classification: Option<crate::MessageClassification>,
}

/// Identify serialized observation content by length and two independently seeded 64-bit
/// hashes, without retaining the content.
///
/// Fingerprints are compared only within one process, so the standard hasher's lack of a
/// stable cross-release algorithm does not matter. An accidental collision between a replay
/// and changed content requires both hashes and the length to agree.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
struct ContentFingerprint {
    length: usize,
    primary: u64,
    secondary: u64,
}

impl ContentFingerprint {
    /// Hash the serialized content.
    fn of(content: &impl serde::Serialize) -> Result<Self, EventSendError> {
        use std::hash::{BuildHasher, Hasher};
        let encoded = serde_json::to_vec(content).map_err(EventSendError::transport)?;
        let seeded = |seed: u8| {
            let mut hasher = FINGERPRINT_HASHER.build_hasher();
            hasher.write_u8(seed);
            hasher.write(&encoded);
            hasher.finish()
        };
        Ok(Self {
            length: encoded.len(),
            primary: seeded(0),
            secondary: seeded(1),
        })
    }
}

/// One process-wide hasher state, so every fingerprint of the same content agrees.
static FINGERPRINT_HASHER: LazyLock<std::collections::hash_map::RandomState> =
    LazyLock::new(std::collections::hash_map::RandomState::new);

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
enum ItemKind {
    UserMessage,
    AgentMessage,
    Reasoning,
    CommandExecution,
    FileChange,
    ToolCall,
}

pub struct ProviderEventStream {
    receiver: UnboundedReceiver<Result<BoundProviderEvent, EventSendError>>,
    state: Arc<Mutex<StreamState>>,
    /// The failure that ended the stream, repeated to every later read.
    failed: Option<EventSendError>,
    pending: Option<BoundProviderEvent>,
    queued: Option<BoundProviderEvent>,
    deadline: tokio::time::Instant,
    /// When the last output delta left the stream; the next one waits out the rest of the window.
    last_output_emission: Option<tokio::time::Instant>,
}

/// Get the stable event name without serializing provider content.
pub fn event_kind(event: &ProviderEvent) -> &'static str {
    match event {
        ProviderEvent::Provider { event } => match event {
            crate::ProviderConnectionEvent::CapabilitiesChanged(..) => {
                "provider.capabilities_changed"
            }
            crate::ProviderConnectionEvent::Warning(..) => "provider.warning",
            crate::ProviderConnectionEvent::Unavailable(..) => "provider.unavailable",
        },
        ProviderEvent::Thread { event, .. } => match event {
            crate::ThreadEvent::Error { .. } => "thread.error",
            crate::ThreadEvent::IdentityResolved(..) => "thread.identity_resolved",
            crate::ThreadEvent::ContextUsage(..) => "thread.context_usage",
            crate::ThreadEvent::TerminalsUpdated(..) => "thread.terminals_updated",
            crate::ThreadEvent::CompactionUpdated { .. } => "thread.compaction_updated",
        },
        ProviderEvent::Turn { event, .. } => match event {
            crate::TurnEvent::Completed(..) => "turn.completed",
            crate::TurnEvent::Error { .. } => "turn.error",
            crate::TurnEvent::Status(_) => "turn.status",
            crate::TurnEvent::TodosChanged => "turn.todos_changed",
            crate::TurnEvent::Started(..) => "turn.started",
            crate::TurnEvent::Usage(..) => "turn.usage",
            crate::TurnEvent::ModelResolved(..) => "turn.model_resolved",
            crate::TurnEvent::InstructionRead(..) => "turn.instruction_read",
        },
        ProviderEvent::Item { event, .. } => match event {
            crate::ItemEvent::Started(start) => match start {
                crate::ItemStart::UserMessage(..) => "item.started.user_message",
                crate::ItemStart::AgentMessage(..) => "item.started.agent_message",
                crate::ItemStart::Reasoning(..) => "item.started.reasoning",
                crate::ItemStart::CommandExecution(..) => "item.started.command_execution",
                crate::ItemStart::FileChange(..) => "item.started.file_change",
                crate::ItemStart::ToolCall(..) => "item.started.tool_call",
            },
            crate::ItemEvent::Completed(finished_item) => match finished_item {
                crate::FinishedItem::UserMessage(..) => "item.completed.user_message",
                crate::FinishedItem::AgentMessage(..) => "item.completed.agent_message",
                crate::FinishedItem::Reasoning(..) => "item.completed.reasoning",
                crate::FinishedItem::CommandExecution(..) => "item.completed.command_execution",
                crate::FinishedItem::FileChange(..) => "item.completed.file_change",
                crate::FinishedItem::ToolCall(..) => "item.completed.tool_call",
            },
            crate::ItemEvent::Message { event } => match event {
                crate::MessageItemEvent::Classified(..) => "item.message.classified",
                crate::MessageItemEvent::Delta(..) => "item.message.delta",
            },
            crate::ItemEvent::Tool { event } => match event {
                crate::ToolItemEvent::DescriptorUpdated(..) => "item.tool.descriptor_updated",
                crate::ToolItemEvent::Input(..) => "item.tool.input",
                crate::ToolItemEvent::OutcomeUnconfirmed => "item.tool.outcome_unconfirmed",
                crate::ToolItemEvent::ExecutionStarted => "item.tool.execution_started",
                crate::ToolItemEvent::Backgrounded => "item.tool.backgrounded",
                crate::ToolItemEvent::Output(..) => "item.tool.output",
                crate::ToolItemEvent::Changes(..) => "item.tool.changes",
            },
        },
        ProviderEvent::Agent { event, .. } => match event {
            crate::AgentEvent::Interaction(_) => "agent.interaction",
            crate::AgentEvent::Lifecycle { event } => match event {
                crate::AgentLifecycleEvent::Started { .. } => "agent.lifecycle.started",
                crate::AgentLifecycleEvent::Updated { .. } => "agent.lifecycle.updated",
                crate::AgentLifecycleEvent::Finished { .. } => "agent.lifecycle.finished",
            },
        },
    }
}

#[derive(Clone)]
pub enum EventSendError {
    /// Preserve a native event failure across the event stream.
    Execution(crate::lifecycle::ExecutionError),
    Closed,
    OwnershipMismatch {
        expected: Box<EventScope>,
        received: Box<EventScope>,
    },
    InvalidTransportData,
    /// Retain a delivery error while keeping its external display generic.
    Transport(Arc<dyn std::error::Error + Send + Sync>),
    Empty,
}

impl fmt::Debug for EventSendError {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Execution(failure) => formatter.debug_tuple("Execution").field(failure).finish(),
            Self::Closed => formatter.write_str("Closed"),
            Self::OwnershipMismatch { expected, received } => formatter
                .debug_struct("OwnershipMismatch")
                .field("expected", expected)
                .field("received", received)
                .finish(),
            Self::InvalidTransportData => formatter.write_str("InvalidTransportData"),
            Self::Transport(_) => formatter.write_str("Transport(<redacted source>)"),
            Self::Empty => formatter.write_str("Empty"),
        }
    }
}

impl EventSendError {
    /// Preserve a typed delivery failure behind the safe generic display.
    pub fn transport(error: impl std::error::Error + Send + Sync + 'static) -> Self {
        Self::Transport(Arc::new(error))
    }
}

impl fmt::Display for EventSendError {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Execution(failure) => {
                write!(formatter, "provider execution failed: {failure}")
            }
            Self::Closed => formatter.write_str("provider event delivery closed"),
            Self::OwnershipMismatch { expected, received } => write!(
                formatter,
                "provider event crosses execution ownership: expected {expected:?}, received {received:?}"
            ),
            Self::InvalidTransportData | Self::Transport(_) => {
                formatter.write_str("invalid provider event transport data")
            }
            Self::Empty => formatter.write_str("provider event queue is empty"),
        }
    }
}

impl std::error::Error for EventSendError {
    fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
        match self {
            Self::Execution(failure) => Some(failure),
            Self::Transport(source) => Some(source.as_ref()),
            Self::Closed
            | Self::OwnershipMismatch { .. }
            | Self::InvalidTransportData
            | Self::Empty => None,
        }
    }
}

/// Create the ordered event stream for one binding.
pub fn channel(
    binding_id: BindingId,
    scope: impl Into<EventScope>,
) -> (ProviderEventSink, ProviderEventStream) {
    let (sender, receiver) = mpsc::unbounded_channel();
    let state = Arc::<Mutex<StreamState>>::default();
    (
        ProviderEventSink {
            binding_id,
            scope: scope.into(),
            sender,
            state: Arc::clone(&state),
        },
        ProviderEventStream {
            receiver,
            state,
            failed: None,
            pending: None,
            queued: None,
            deadline: tokio::time::Instant::now(),
            last_output_emission: None,
        },
    )
}

/// Lock the shared records even if another holder panicked.
fn lock_state(state: &Mutex<StreamState>) -> MutexGuard<'_, StreamState> {
    state.lock().unwrap_or_else(PoisonError::into_inner)
}

impl ProviderEventSink {
    /// Get the binding generation that owns every event sent through this sink.
    pub fn binding_id(&self) -> &BindingId {
        &self.binding_id
    }

    /// Reject sends once this binding has failed or lost its sole receiver.
    pub fn check(&self) -> Result<(), EventSendError> {
        if let Some(error) = &lock_state(&self.state).failure {
            return Err(error.clone());
        }
        if self.sender.is_closed() {
            return Err(EventSendError::Closed);
        }
        Ok(())
    }

    /// Get the last published event sequence, even if the receiver has not read it yet.
    pub fn watermark(&self) -> crate::EventSequence {
        lock_state(&self.state).published
    }

    pub fn scope(&self) -> &EventScope {
        &self.scope
    }

    pub fn invocation_scope(&self) -> Result<&InvocationScope, ProviderError> {
        self.scope.invocation().ok_or_else(|| {
            ProviderError::failure(
                crate::error::ProviderOperation::TurnStart,
                crate::error::ProviderErrorKind::Rejected,
            )
        })
    }

    /// Restrict a session event sink to a single invocation.
    pub fn invocation_sink(&self, invocation: &InvocationScope) -> Result<Self, EventSendError> {
        self.bind_scope(EventScope::from(invocation.clone()))
    }

    /// Restrict a session event sink to the supplied scope.
    pub fn bind_scope(&self, received: EventScope) -> Result<Self, EventSendError> {
        if !matches!(self.scope, EventScope::Binding { .. })
            || self.scope.thread_id() != received.thread_id()
        {
            return Err(EventSendError::OwnershipMismatch {
                expected: Box::new(self.scope.clone()),
                received: Box::new(received),
            });
        }
        Ok(Self {
            scope: received,
            ..self.clone()
        })
    }

    /// Fence connection-owned observation loss independently of any active turn.
    fn unavailable(&self, failure: crate::ProviderOperationError) {
        self.fence_unavailable(
            failure,
            crate::ExecutionError::ResultUnconfirmed,
            None,
            None,
        );
    }

    /// Fence connection-owned observation loss with its known cause, so the first
    /// recorded failure reports what actually happened rather than a generic loss.
    pub async fn unavailable_because(
        &self,
        failure: crate::ProviderOperationError,
        execution_error: crate::ExecutionError,
    ) {
        self.fence_unavailable(failure, execution_error, None, None);
    }

    /// Publish the availability notice, then record the failure that ends the stream.
    fn fence_unavailable(
        &self,
        failure: crate::ProviderOperationError,
        execution_error: crate::ExecutionError,
        detail: Option<&str>,
        cause: Option<Box<ProviderError>>,
    ) {
        let message = crate::SanitizedMessage::new(
            detail
                .filter(|text| !text.trim().is_empty())
                .unwrap_or("Could not read the provider result or clean up the turn"),
        )
        .expect("a missing or blank message uses the nonempty fallback");
        let notice = ProviderEvent::Provider {
            event: crate::ProviderConnectionEvent::Unavailable(crate::ProviderUnavailable {
                failure,
                message,
                cause,
            }),
        };
        let mut state = lock_state(&self.state);
        if state.failure.is_none() {
            let _ = self.publish(&mut state, notice);
        }
        self.record_failure(&mut state, EventSendError::Execution(execution_error));
    }

    /// Publish changes to the connection's capabilities.
    pub async fn capabilities_changed(
        &self,
        capabilities: crate::CapabilityManifest,
    ) -> Result<(), EventSendError> {
        self.send(ProviderEvent::Provider {
            event: crate::ProviderConnectionEvent::CapabilitiesChanged(capabilities),
        })
    }

    /// Create an activity writer that shares this connection's event order.
    pub fn activity_writer(&self) -> AdapterActivityWriter {
        AdapterActivityWriter { sink: self.clone() }
    }

    /// Claim the only publisher allowed to start and finish this turn.
    pub fn turn_publisher(
        &self,
        address: crate::TurnAddress,
    ) -> Result<TurnPublisher, ProviderError> {
        if !address
            .scope
            .matches_turn(&address.thread_id, &address.turn_id)
            || self.scope.thread_id() != &address.scope.thread_id
        {
            return Err(crate::ProviderOperationError::new(
                crate::ProviderOperation::TurnStart,
                crate::ProviderErrorKind::WrongInvocation,
            )
            .into());
        }
        let sink = if self.scope.invocation() == Some(&address.scope) {
            self.clone()
        } else {
            self.invocation_sink(&address.scope)?
        };
        {
            let mut state = lock_state(&self.state);
            let key = (address.thread_id.clone(), address.turn_id.clone());
            if state.claimed.contains(&key)
                || state
                    .registered
                    .get(&address.turn_id)
                    .is_some_and(|registered| registered != &address)
            {
                return Err(crate::ProviderOperationError::new(
                    crate::ProviderOperation::TurnStart,
                    crate::ProviderErrorKind::WrongInvocation,
                )
                .into());
            }
            state
                .registered
                .insert(address.turn_id.clone(), address.clone());
            state.claimed.insert(key);
        }
        Ok(TurnPublisher(NativeTurnStart {
            sink,
            address,
            started_at_ms: watch::Sender::new(None),
        }))
    }

    /// Register a native child turn and claim its publisher.
    pub fn child_turn_publisher(
        &self,
        address: crate::TurnAddress,
    ) -> Result<TurnPublisher, ProviderError> {
        let writer = self
            .activity_writer()
            .register_child_turn(address.clone())?;
        writer.sink.turn_publisher(address)
    }

    /// Register the turn before publishing its first event. Reject a conflicting address.
    fn register_turn(&self, address: &crate::TurnAddress) -> Result<(), EventSendError> {
        let mut state = lock_state(&self.state);
        let registered = state
            .registered
            .entry(address.turn_id.clone())
            .or_insert_with(|| address.clone());
        if registered != address {
            return Err(EventSendError::Execution(
                crate::ExecutionError::ownership_conflict(),
            ));
        }
        Ok(())
    }

    /// Validate, record, and queue one event. Any rejection ends the stream.
    fn send(&self, event: ProviderEvent) -> Result<(), EventSendError> {
        let mut state = lock_state(&self.state);
        self.send_locked(&mut state, event)
            .inspect_err(|error| self.record_failure(&mut state, error.clone()))
    }

    fn send_locked(
        &self,
        state: &mut StreamState,
        event: ProviderEvent,
    ) -> Result<(), EventSendError> {
        self.validate_scope(state, &event)?;
        let Some(event) = state.retain_prestart_model(event) else {
            return Ok(());
        };
        if !state.record_event(&event)? {
            return Ok(());
        }
        self.publish(state, event)
    }

    /// Publish a turn's start, followed by the model metadata retained before it.
    fn start_turn(
        &self,
        address: &crate::TurnAddress,
        start: crate::turn::TurnStarted,
    ) -> Result<(), EventSendError> {
        let key = (address.thread_id.clone(), address.turn_id.clone());
        let turn_event = |event| ProviderEvent::Turn {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            event,
        };
        let started = turn_event(crate::TurnEvent::Started(start));
        let mut state = lock_state(&self.state);
        self.validate_scope(&state, &started)?;
        state.record_event(&started)?;
        let models = state.pending_models.remove(&key).unwrap_or_default();
        let model_events = models
            .into_iter()
            .map(|model| turn_event(crate::TurnEvent::ModelResolved(model)));
        for event in std::iter::once(started).chain(model_events) {
            self.publish(&mut state, event)
                .inspect_err(|error| self.record_failure(&mut state, error.clone()))?;
        }
        state.started.insert(key);
        state.resolution_changed.notify_waiters();
        Ok(())
    }

    /// Queue a validated event under the next sequence.
    fn publish(&self, state: &mut StreamState, event: ProviderEvent) -> Result<(), EventSendError> {
        let sequence = state
            .published
            .successor()
            .ok_or(EventSendError::Execution(
                crate::ExecutionError::InvalidRequiredEvent,
            ))?;
        if let ProviderEvent::Turn {
            thread_id,
            turn_id,
            event: crate::TurnEvent::Completed(_),
        } = &event
        {
            state.closed.insert((thread_id.clone(), turn_id.clone()));
        }
        self.sender
            .send(Ok(BoundProviderEvent {
                binding_id: self.binding_id.clone(),
                sequence,
                event,
            }))
            .map_err(|_| EventSendError::Closed)?;
        state.published = sequence;
        Ok(())
    }

    /// End the stream after the events already accepted. Only the first failure is kept.
    pub fn fail(&self, error: EventSendError) {
        self.record_failure(&mut lock_state(&self.state), error);
    }

    fn record_failure(&self, state: &mut StreamState, error: EventSendError) {
        if state.failure.is_none() {
            state.failure = Some(error.clone());
            let _ = self.sender.send(Err(error));
        }
        state.resolution_changed.notify_waiters();
    }

    fn validate_scope(
        &self,
        state: &StreamState,
        event: &ProviderEvent,
    ) -> Result<(), EventSendError> {
        if let Some(error) = &state.failure {
            return Err(error.clone());
        }
        if let ProviderEvent::Thread {
            thread_id,
            event: crate::ThreadEvent::CompactionUpdated { compaction, .. },
        } = event
            && compaction.thread_id != thread_id.as_str()
        {
            return Err(EventSendError::Execution(
                crate::ExecutionError::ownership_conflict(),
            ));
        }
        let (thread, turn) = match event {
            ProviderEvent::Thread {
                thread_id,
                event: crate::ThreadEvent::CompactionUpdated { turn_id, .. },
            } => (Some(thread_id), turn_id.as_ref()),
            ProviderEvent::Thread { thread_id, .. } => (Some(thread_id), None),
            ProviderEvent::Turn {
                thread_id, turn_id, ..
            }
            | ProviderEvent::Item {
                thread_id, turn_id, ..
            } => (Some(thread_id), Some(turn_id)),
            ProviderEvent::Provider { .. } | ProviderEvent::Agent { .. } => (None, None),
        };
        if turn.is_some_and(|turn| state.not_started.contains_key(turn)) {
            return Err(EventSendError::Execution(
                crate::ExecutionError::UnexpectedExecution,
            ));
        }
        if thread.is_some_and(|thread| thread != self.scope.thread_id())
            || turn.is_some_and(|turn| {
                self.scope
                    .invocation()
                    .is_none_or(|scope| &scope.turn_id != turn)
            })
        {
            return Err(EventSendError::Execution(
                crate::ExecutionError::ownership_conflict(),
            ));
        }
        Ok(())
    }
}

impl StreamState {
    /// Retain a model reported before its turn starts, until `start_turn` publishes it.
    fn retain_prestart_model(&mut self, event: ProviderEvent) -> Option<ProviderEvent> {
        if let ProviderEvent::Turn {
            thread_id,
            turn_id,
            event: crate::TurnEvent::ModelResolved(model),
        } = &event
        {
            let key = (thread_id.clone(), turn_id.clone());
            if !self.started.contains(&key) {
                self.pending_models
                    .entry(key)
                    .or_default()
                    .push(model.clone());
                return None;
            }
        }
        Some(event)
    }

    /// Record the item state for an event that passed scope validation.
    /// Skip identical replays and late text deltas. A conflicting replay fails the stream.
    fn record_event(&mut self, event: &ProviderEvent) -> Result<bool, EventSendError> {
        if let ProviderEvent::Turn {
            thread_id,
            turn_id,
            event: crate::TurnEvent::Started(_),
        } = event
            && self.closed.contains(&(thread_id.clone(), turn_id.clone()))
        {
            return Err(EventSendError::Execution(
                crate::ExecutionError::UnexpectedExecution,
            ));
        }
        if let ProviderEvent::Item {
            thread_id,
            turn_id,
            item_id,
            event,
        } = event
        {
            let invalid = || EventSendError::Execution(crate::ExecutionError::ownership_conflict());
            let retired = || EventSendError::Execution(crate::ExecutionError::UnexpectedExecution);
            let key = (thread_id.clone(), turn_id.clone());
            let turn_completed = self.closed.contains(&key);
            // A provider may restart its item sequence for each native turn.
            let address = (key.0, key.1, item_id.clone());
            match event {
                crate::ItemEvent::Started(start) => {
                    let kind = match start {
                        crate::ItemStart::UserMessage(_) => ItemKind::UserMessage,
                        crate::ItemStart::AgentMessage(_) => ItemKind::AgentMessage,
                        crate::ItemStart::Reasoning(_) => ItemKind::Reasoning,
                        crate::ItemStart::CommandExecution(_) => ItemKind::CommandExecution,
                        crate::ItemStart::FileChange(_) => ItemKind::FileChange,
                        crate::ItemStart::ToolCall(_) => ItemKind::ToolCall,
                    };
                    let initial = ContentFingerprint::of(start)?;
                    if let Some(previous) = self.items.get(&address) {
                        if previous.kind != kind || previous.initial != initial {
                            return Err(invalid());
                        }
                        return Ok(false);
                    }
                    if turn_completed {
                        return Err(retired());
                    }
                    self.items.insert(
                        address,
                        ItemState {
                            kind,
                            initial,
                            terminal_digest: None,
                            background: false,
                            executing: false,
                            classification: match start {
                                crate::ItemStart::AgentMessage(start) => Some(start.classification),
                                crate::ItemStart::UserMessage(_)
                                | crate::ItemStart::Reasoning(_)
                                | crate::ItemStart::CommandExecution(_)
                                | crate::ItemStart::FileChange(_)
                                | crate::ItemStart::ToolCall(_) => None,
                            },
                        },
                    );
                }
                crate::ItemEvent::Message { event } => {
                    let item = self.items.get_mut(&address).ok_or_else(invalid)?;
                    if !matches!(
                        item.kind,
                        ItemKind::UserMessage | ItemKind::AgentMessage | ItemKind::Reasoning
                    ) {
                        return Err(invalid());
                    }
                    match event {
                        crate::MessageItemEvent::Delta(_) => {
                            if turn_completed || item.terminal_digest.is_some() {
                                return Ok(false);
                            }
                        }
                        crate::MessageItemEvent::Classified(incoming) => {
                            let current = item.classification.as_mut().ok_or_else(invalid)?;
                            if turn_completed && current != incoming {
                                return Err(retired());
                            }
                            match (*current, *incoming) {
                                (_, crate::MessageClassification::Unclassified) => {}
                                (
                                    crate::MessageClassification::Unclassified,
                                    crate::MessageClassification::Known(_),
                                ) => *current = *incoming,
                                (
                                    crate::MessageClassification::Known(prior),
                                    crate::MessageClassification::Known(next),
                                ) if prior == next => {}
                                (
                                    crate::MessageClassification::Known(_),
                                    crate::MessageClassification::Known(_),
                                ) => return Err(invalid()),
                            }
                        }
                    }
                }
                crate::ItemEvent::Tool { event } => {
                    let item = self.items.get_mut(&address).ok_or_else(invalid)?;
                    if !matches!(
                        item.kind,
                        ItemKind::CommandExecution | ItemKind::FileChange | ItemKind::ToolCall
                    ) {
                        return Err(invalid());
                    }
                    if turn_completed && (!item.background || item.terminal_digest.is_some()) {
                        return Err(retired());
                    }
                    match event {
                        crate::ToolItemEvent::OutcomeUnconfirmed => {
                            if item.terminal_digest.is_none() {
                                return Err(invalid());
                            }
                        }
                        crate::ToolItemEvent::ExecutionStarted => {
                            if item.terminal_digest.is_some() {
                                return Err(retired());
                            }
                            item.executing = true;
                        }
                        crate::ToolItemEvent::Backgrounded => {
                            if item.kind != ItemKind::CommandExecution
                                || !item.executing
                                || item.terminal_digest.is_some()
                            {
                                return Err(invalid());
                            }
                            item.background = true;
                        }
                        crate::ToolItemEvent::DescriptorUpdated(_)
                        | crate::ToolItemEvent::Input(_)
                        | crate::ToolItemEvent::Output(_)
                        | crate::ToolItemEvent::Changes(_) => {}
                    }
                }
                crate::ItemEvent::Completed(finished_item) => {
                    let item = self.items.get_mut(&address).ok_or_else(invalid)?;

                    let kind = match finished_item {
                        crate::FinishedItem::UserMessage(_) => ItemKind::UserMessage,
                        crate::FinishedItem::AgentMessage(_) => ItemKind::AgentMessage,
                        crate::FinishedItem::Reasoning(_) => ItemKind::Reasoning,
                        crate::FinishedItem::CommandExecution(_) => ItemKind::CommandExecution,
                        crate::FinishedItem::FileChange(_) => ItemKind::FileChange,
                        crate::FinishedItem::ToolCall(_) => ItemKind::ToolCall,
                    };
                    if item.kind != kind {
                        return Err(invalid());
                    }
                    let encoded = ContentFingerprint::of(finished_item)?;
                    match &item.terminal_digest {
                        Some(previous) if previous != &encoded => return Err(invalid()),
                        Some(_) => return Ok(false),
                        None => {
                            if turn_completed && !item.background {
                                return Err(retired());
                            }
                            item.terminal_digest = Some(encoded);
                        }
                    }
                }
            }
        }
        Ok(true)
    }
}

impl ProviderEventStream {
    /// Create a read-only view of original turn registrations that outlives this receiver.
    pub fn registrations(&self) -> TurnRegistrationReader {
        TurnRegistrationReader {
            state: Arc::clone(&self.state),
        }
    }

    pub fn try_next(&mut self) -> Result<Option<BoundProviderEvent>, EventSendError> {
        match self.try_recv() {
            Ok(event) => Ok(Some(event)),
            Err(EventSendError::Empty | EventSendError::Closed) => Ok(None),
            Err(error) => Err(error),
        }
    }

    /// Report a recorded failure even while accepted events remain queued.
    pub fn check(&self) -> Result<(), EventSendError> {
        match &lock_state(&self.state).failure {
            Some(error) => Err(error.clone()),
            None => Ok(()),
        }
    }

    pub async fn recv(&mut self) -> Result<Option<BoundProviderEvent>, EventSendError> {
        if self.pending.is_none() {
            self.pending = match self.queued.take() {
                Some(event) => Some(event),
                None => self.receive().await?,
            };
            // The first delta of a burst leaves at once. Later deltas merge until one window has
            // passed since the previous emission, so a burst still publishes at most once a window.
            let now = tokio::time::Instant::now();
            self.deadline = self
                .last_output_emission
                .map_or(now, |emitted| (emitted + OUTPUT_WINDOW).max(now));
        }
        while self
            .pending
            .as_ref()
            .is_some_and(|pending| can_extend(&pending.event))
        {
            // A failure read here is repeated by the next call, after this output leaves.
            let Ok(Ok(Some(event))) = tokio::time::timeout_at(self.deadline, self.receive()).await
            else {
                break;
            };
            if let Some(pending) = &mut self.pending
                && merge_output(&mut pending.event, &event.event)
            {
                pending.sequence = event.sequence;
            } else {
                self.queued = Some(event);
                break;
            }
        }
        if self
            .pending
            .as_ref()
            .is_some_and(|pending| output_text(&pending.event).is_some())
        {
            self.last_output_emission = Some(tokio::time::Instant::now());
        }
        Ok(self.pending.take())
    }

    pub fn try_recv(&mut self) -> Result<BoundProviderEvent, EventSendError> {
        let mut event = match self.pending.take().or_else(|| self.queued.take()) {
            Some(event) => event,
            None => self.try_receive()?,
        };
        while can_extend(&event.event) {
            // A failure read here is repeated by the next call, after this output leaves.
            let Ok(next) = self.try_receive() else {
                break;
            };
            if !merge_output(&mut event.event, &next.event) {
                self.queued = Some(next);
                break;
            }
            event.sequence = next.sequence;
        }
        Ok(event)
    }

    async fn receive(&mut self) -> Result<Option<BoundProviderEvent>, EventSendError> {
        if let Some(error) = &self.failed {
            return Err(error.clone());
        }
        let received = self.receiver.recv().await.transpose();
        self.retain_failure(received)
    }

    fn try_receive(&mut self) -> Result<BoundProviderEvent, EventSendError> {
        if let Some(error) = &self.failed {
            return Err(error.clone());
        }
        match self.receiver.try_recv() {
            Ok(received) => self.retain_failure(received),
            Err(TryRecvError::Empty) => Err(EventSendError::Empty),
            Err(TryRecvError::Disconnected) => Err(EventSendError::Closed),
        }
    }

    /// Keep the failure that ended the stream so later reads report it instead of waiting.
    fn retain_failure<T>(
        &mut self,
        received: Result<T, EventSendError>,
    ) -> Result<T, EventSendError> {
        received.inspect_err(|error| self.failed = Some(error.clone()))
    }
}

/// How long output deltas for one item merge before the stream emits them.
const OUTPUT_WINDOW: Duration = Duration::from_millis(16);

/// The most text that merged output deltas can carry in one event.
const OUTPUT_BYTES: usize = 64 * 1024;

impl ProviderEvent {
    /// Append `following` to this output delta when both extend the same item.
    ///
    /// Returns `false` and leaves both events unchanged when they are not adjacent output for one
    /// thread, turn, and item, or when the merged text would pass the 64 KiB merge boundary.
    pub fn coalesce_output(&mut self, following: &ProviderEvent) -> bool {
        merge_output(self, following)
    }
}

/// Report whether later output for the same item can still join this event.
fn can_extend(event: &ProviderEvent) -> bool {
    output_text(event).is_some_and(|text| text.len() < OUTPUT_BYTES)
}

fn output_text(event: &ProviderEvent) -> Option<&str> {
    match event {
        ProviderEvent::Item {
            event:
                crate::message::ItemEvent::Message {
                    event: crate::message::MessageItemEvent::Delta(text),
                },
            ..
        }
        | ProviderEvent::Item {
            event:
                crate::message::ItemEvent::Tool {
                    event: crate::tool::ToolItemEvent::Output(TextUpdate::Append(text)),
                },
            ..
        } => Some(text),
        ProviderEvent::Provider { .. }
        | ProviderEvent::Thread { .. }
        | ProviderEvent::Turn { .. }
        | ProviderEvent::Item { .. }
        | ProviderEvent::Agent { .. } => None,
    }
}

fn output_bytes(event: &ProviderEvent) -> usize {
    output_text(event).map_or(0, str::len)
}

fn merge_output(pending: &mut ProviderEvent, event: &ProviderEvent) -> bool {
    if output_bytes(pending).saturating_add(output_bytes(event)) > OUTPUT_BYTES {
        return false;
    }
    match (pending, event) {
        (
            ProviderEvent::Item {
                thread_id: prior_thread,
                turn_id: prior_turn,
                item_id: prior_item,
                event:
                    crate::message::ItemEvent::Message {
                        event: crate::message::MessageItemEvent::Delta(previous),
                    },
            },
            ProviderEvent::Item {
                thread_id,
                turn_id,
                item_id,
                event:
                    crate::message::ItemEvent::Message {
                        event: crate::message::MessageItemEvent::Delta(text),
                    },
            },
        )
        | (
            ProviderEvent::Item {
                thread_id: prior_thread,
                turn_id: prior_turn,
                item_id: prior_item,
                event:
                    crate::message::ItemEvent::Tool {
                        event: crate::tool::ToolItemEvent::Output(TextUpdate::Append(previous)),
                    },
            },
            ProviderEvent::Item {
                thread_id,
                turn_id,
                item_id,
                event:
                    crate::message::ItemEvent::Tool {
                        event: crate::tool::ToolItemEvent::Output(TextUpdate::Append(text)),
                    },
            },
        ) if prior_thread == thread_id && prior_turn == turn_id && prior_item == item_id => {
            previous.push_str(text);
            true
        }
        _ => false,
    }
}

/// Read immutable native turn registrations independently of the sole event receiver.
#[derive(Clone)]
pub struct TurnRegistrationReader {
    state: Arc<Mutex<StreamState>>,
}

impl TurnRegistrationReader {
    /// Get the last published sequence before looking up a turn.
    pub fn watermark(&self) -> crate::EventSequence {
        lock_state(&self.state).published
    }

    /// Report whether a registered turn names this thread, without selecting any turn.
    pub fn thread_registered(&self, thread_id: &crate::ThreadId) -> bool {
        lock_state(&self.state)
            .registered
            .values()
            .any(|address| &address.thread_id == thread_id)
    }

    /// Get a definitive no-start operation error retained after successful native collection.
    pub fn not_started_error(&self, turn_id: &crate::TurnId) -> Option<ProviderError> {
        lock_state(&self.state).not_started.get(turn_id).cloned()
    }

    /// Observe the original runner's start or collected no-start result after an operation waiter expires.
    pub async fn start_result(&self, turn_id: &crate::TurnId) -> Result<(), ProviderError> {
        let changed = {
            let state = lock_state(&self.state);
            if !state.registered.contains_key(turn_id) {
                return Err(crate::ProviderOperationError::new(
                    crate::ProviderOperation::TurnStart,
                    crate::ProviderErrorKind::WrongInvocation,
                )
                .into());
            }
            Arc::clone(&state.resolution_changed)
        };
        loop {
            let notified = changed.notified();
            tokio::pin!(notified);
            notified.as_mut().enable();
            {
                let state = lock_state(&self.state);
                if let Some(error) = state.not_started.get(turn_id) {
                    return Err(error.clone());
                }
                if let Some(address) = state.registered.get(turn_id)
                    && state
                        .started
                        .contains(&(address.thread_id.clone(), address.turn_id.clone()))
                {
                    return Ok(());
                }
                if let Some(error) = &state.failure {
                    return Err(error.clone().into());
                }
            }
            notified.await;
        }
    }

    /// Get the original turn address even after the active turn changes.
    pub fn registered_turn(&self, turn_id: &crate::TurnId) -> Option<crate::TurnAddress> {
        lock_state(&self.state).registered.get(turn_id).cloned()
    }
}

/// Publish native activity without ending a turn or sending host notifications.
///
/// Only the turn publisher can report the final result.
/// ```compile_fail
/// use forge_provider_api::{AdapterActivityWriter, CompletedTurn, ProviderEvent, ThreadId, TurnId, TurnEvent};
/// fn finish(writer: &AdapterActivityWriter, thread_id: ThreadId, turn_id: TurnId, completed: CompletedTurn) {
///     let _ = writer.send_wait(ProviderEvent::Turn { thread_id, turn_id, event: TurnEvent::Completed(completed) });
/// }
/// ```
/// Distinct ID categories cannot be exchanged:
/// ```compile_fail
/// use forge_provider_api::{AdapterActivity, ThreadId, TurnId, TurnMetadataEvent, ProviderOperationError};
/// fn swapped(thread_id: ThreadId, turn_id: TurnId, error: ProviderOperationError) {
///     let _ = AdapterActivity::Turn { thread_id: turn_id, turn_id: thread_id, event: TurnMetadataEvent::Error { error, message: None } };
/// }
/// ```
#[derive(Clone)]
pub struct AdapterActivityWriter {
    sink: ProviderEventSink,
}

impl AdapterActivityWriter {
    /// Get the original provider binding.
    pub fn binding_id(&self) -> &BindingId {
        self.sink.binding_id()
    }
    /// Get the event scope of this writer.
    pub fn scope(&self) -> &EventScope {
        self.sink.scope()
    }
    /// Reject callbacks after the original binding has failed or lost its event reader.
    pub fn check(&self) -> Result<(), EventSendError> {
        self.sink.check()
    }

    /// Get the original admitted scope for turn-owned callbacks.
    pub fn invocation_scope(&self) -> Result<&InvocationScope, ProviderError> {
        self.sink.invocation_scope()
    }
    /// Bind child activity to the registered native turn.
    pub fn register_child_turn(&self, address: crate::TurnAddress) -> Result<Self, EventSendError> {
        if !address
            .scope
            .thread_id
            .shares_namespace(self.sink.scope.thread_id())
            || !address
                .scope
                .matches_turn(&address.thread_id, &address.turn_id)
        {
            return Err(EventSendError::Execution(
                crate::ExecutionError::ownership_conflict(),
            ));
        }
        self.sink.register_turn(&address)?;
        Ok(Self {
            sink: ProviderEventSink {
                scope: address.scope.into(),
                ..self.sink.clone()
            },
        })
    }
    /// Publish permitted activity in stream order.
    pub async fn send_wait(&self, activity: crate::AdapterActivity) -> Result<(), EventSendError> {
        self.sink.send(activity.into())
    }
    /// Record the first observation failure and end the stream after its accepted events.
    pub fn fail(&self, error: EventSendError) {
        self.sink.fail(error);
    }
}

/// Own lifecycle publication for one claimed turn on behalf of the provider runtime's runner.
pub struct TurnPublisher(NativeTurnStart);

/// Report a native start without gaining permission to end the turn.
#[derive(Clone)]
pub struct NativeTurnStart {
    sink: ProviderEventSink,
    address: crate::TurnAddress,
    /// Native start time, set only after the stream accepts the start event.
    started_at_ms: watch::Sender<Option<i64>>,
}

impl TurnPublisher {
    /// Create the adapter's restricted positive-start capability.
    pub fn start_handle(&self) -> NativeTurnStart {
        self.0.clone()
    }
    /// Check whether positively attributed native work began.
    pub async fn has_started(&self) -> bool {
        self.0.is_started()
    }
    /// Stop accepting turn-bound events at the native boundary before resource collection can wait.
    pub async fn native_ended(&self) {
        let NativeTurnStart { sink, address, .. } = &self.0;
        lock_state(&sink.state)
            .closed
            .insert((address.thread_id.clone(), address.turn_id.clone()));
    }

    /// Publish one collected native result without changing its outcome.
    pub async fn completed(
        self,
        result: crate::TurnResult,
        collected_at_ms: i64,
    ) -> Result<crate::CompletedTurn, ProviderError> {
        let NativeTurnStart {
            sink,
            address,
            started_at_ms,
        } = self.0;
        let valid_timestamp = started_at_ms
            .borrow()
            .is_some_and(|started| result.completed_at_ms() >= started);
        if !valid_timestamp {
            let failure = crate::ProviderOperationError::new(
                crate::ProviderOperation::TurnStart,
                crate::ProviderErrorKind::Protocol,
            )
            .at_phase(
                crate::ProviderPhase::ReadingResult,
                crate::FailureDisposition::Invalidated,
            );
            sink.unavailable(failure);
            return Err(failure.into());
        }
        let completed = crate::CompletedTurn::new(result, collected_at_ms);
        sink.send(ProviderEvent::Turn {
            thread_id: address.thread_id,
            turn_id: address.turn_id,
            event: crate::TurnEvent::Completed(completed.clone()),
        })?;
        Ok(completed)
    }
    /// Record that the native call never started, without sending a turn result.
    pub fn not_started(self, error: ProviderError) {
        if self.0.is_started() {
            return;
        }
        let NativeTurnStart { sink, address, .. } = self.0;
        let mut state = lock_state(&sink.state);
        state
            .pending_models
            .remove(&(address.thread_id, address.turn_id.clone()));
        state.not_started.entry(address.turn_id).or_insert(error);
        state.resolution_changed.notify_waiters();
    }

    /// Fence the original connection while preserving the operation's first failure.
    /// Retain the complete operation error across the live observation boundary.
    pub async fn unavailable_with_cause(
        &self,
        failure: crate::ProviderOperationError,
        cause: &ProviderError,
    ) {
        let execution_error = match cause.primary_cause().outcome() {
            ProviderError::Execution(execution_error) => execution_error.clone(),
            _ => crate::ExecutionError::ResultUnconfirmed,
        };
        let detail = cause
            .message()
            .map(str::to_owned)
            .unwrap_or_else(|| cause.to_string());
        self.0.sink.fence_unavailable(
            failure,
            execution_error,
            Some(&detail),
            Some(Box::new(cause.clone())),
        );
    }
}

impl NativeTurnStart {
    /// Get whether positive native start has crossed its ordered publication boundary.
    pub fn is_started(&self) -> bool {
        self.started_at_ms.borrow().is_some()
    }

    /// Wait for positive native start without changing input acceptance or owning cancellation.
    pub async fn wait_started(&self) {
        let mut started = self.started_at_ms.subscribe();
        // This handle keeps the channel open, so the wait ends only on a start.
        let _ = started.wait_for(Option::is_some).await;
    }

    /// Publish the first positive start once, preserving its original native timestamp.
    pub async fn publish_started(&self, started_at_ms: i64) -> Result<(), ProviderError> {
        self.publish_start(crate::turn::TurnStarted::new(started_at_ms))
    }

    /// Publish a positive start with the provider's own turn ID.
    ///
    /// Keep the native ID for diagnostics. The normalized turn ID still routes events.
    pub async fn publish_started_with_id(
        &self,
        started_at_ms: i64,
        native_turn_id: crate::TurnId,
    ) -> Result<(), ProviderError> {
        self.publish_start(crate::turn::TurnStarted {
            started_at_ms,
            native_turn_id: Some(native_turn_id),
        })
    }

    fn publish_start(&self, start: crate::turn::TurnStarted) -> Result<(), ProviderError> {
        let mut result = Ok(());
        // The channel lock serializes concurrent starts, so only the first reaches the stream.
        self.started_at_ms.send_if_modified(|started_at_ms| {
            if started_at_ms.is_some() {
                return false;
            }
            let native_start_ms = start.started_at_ms;
            result = self.sink.start_turn(&self.address, start);
            *started_at_ms = result.is_ok().then_some(native_start_ms);
            result.is_ok()
        });
        result?;
        Ok(())
    }
}
