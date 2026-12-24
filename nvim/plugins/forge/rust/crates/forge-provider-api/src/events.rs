use std::{
    fmt, io,
    sync::LazyLock,
    time::{Duration, Instant},
};

use forge_protocol::outbound::{self, MessageReceiver, MessageSender};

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
    sender: MessageSender,
    failure: std::sync::Arc<std::sync::Mutex<Option<EventSendError>>>,
    send_lock: std::sync::Arc<tokio::sync::Mutex<()>>,
    published: std::sync::Arc<std::sync::atomic::AtomicU64>,
    observer: Vec<std::sync::Arc<dyn EventObserver>>,
    turns: std::sync::Arc<std::sync::Mutex<TurnRegistry>>,
}

#[derive(Default)]
struct TurnRegistry {
    // The queue encodes events as bytes. Keep process-local errors keyed by the
    // ordered envelope until the receiver consumes that exact notice.
    unavailable_causes: std::collections::HashMap<u64, Box<ProviderError>>,
    claimed: std::collections::HashSet<(crate::ThreadId, crate::TurnId)>,
    registered: std::collections::HashMap<crate::TurnId, crate::TurnAddress>,
    started: std::collections::HashSet<(crate::ThreadId, crate::TurnId)>,
    /// Either a native end or a published result closes a turn to foreground item updates.
    closed: std::collections::HashSet<(crate::ThreadId, crate::TurnId)>,
    not_started: std::collections::HashMap<crate::TurnId, ProviderError>,
    resolution_changed: std::sync::Arc<tokio::sync::Notify>,
    pending_models:
        std::collections::HashMap<(crate::ThreadId, crate::TurnId), Vec<crate::ResolvedModel>>,
    items: std::collections::HashMap<(crate::ThreadId, crate::TurnId, crate::ItemId), ItemState>,
    identical_replays: u64,
}

/// Choose whether a busy send lock fences the stream.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
enum SendContention {
    /// The lost event is required observation, so contention records stream loss.
    Fence,
    /// The caller fences with its own known cause immediately afterward.
    Report,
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
    fn of(encoded: &[u8]) -> Self {
        use std::hash::{BuildHasher, Hasher};
        let seeded = |seed: u8| {
            let mut hasher = FINGERPRINT_HASHER.build_hasher();
            hasher.write_u8(seed);
            hasher.write(encoded);
            hasher.finish()
        };
        Self {
            length: encoded.len(),
            primary: seeded(0),
            secondary: seeded(1),
        }
    }
}

/// One process-wide hasher state, so every fingerprint of the same content agrees.
static FINGERPRINT_HASHER: std::sync::LazyLock<std::collections::hash_map::RandomState> =
    std::sync::LazyLock::new(std::collections::hash_map::RandomState::new);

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
    binding_id: BindingId,
    input: EventReceiver,
    pending: Option<BoundProviderEvent>,
    queued: Option<BoundProviderEvent>,
    deadline: tokio::time::Instant,
    /// When the last output delta left the stream; the next one waits out the rest of the window.
    last_output_emission: Option<tokio::time::Instant>,
    deferred_error: Option<EventSendError>,
    turns: std::sync::Arc<std::sync::Mutex<TurnRegistry>>,
    published: std::sync::Arc<std::sync::atomic::AtomicU64>,
}

struct EventReceiver {
    receiver: MessageReceiver,
    failure: std::sync::Arc<std::sync::Mutex<Option<EventSendError>>>,
    transfer: Option<(usize, usize, usize, String)>,
    binding_id: BindingId,
    received: crate::EventSequence,
}

// Only the in-process provider queue carries these offsets. Durable receipts omit them.
static NATIVE_WAIT_CLOCK: LazyLock<Instant> = LazyLock::new(Instant::now);

#[derive(serde::Deserialize, serde::Serialize)]
struct EventPart {
    forge_event_part: forge_protocol::transfer::JsonPart,
}

#[derive(serde::Deserialize)]
#[serde(untagged)]
enum QueueFrame {
    Part(EventPart),
    Event(Box<ReceivedEnvelope>),
}

#[derive(serde::Deserialize)]
struct ReceivedEnvelope {
    #[serde(flatten)]
    observation: BoundProviderEvent,
    failure_message: Option<String>,
    native_tool_wait_offsets_ns: Option<Vec<(i64, i64)>>,
}

/// Carry live failure text and timing only on the in-process queue, outside saved event data.
#[derive(serde::Serialize)]
struct QueueEnvelope<'a> {
    #[serde(flatten)]
    observation: &'a BoundProviderEvent,
    #[serde(skip_serializing_if = "Option::is_none")]
    failure_message: Option<&'a str>,
    #[serde(skip_serializing_if = "Option::is_none")]
    native_tool_wait_offsets_ns: Option<Vec<(i64, i64)>>,
}

impl<'a> QueueEnvelope<'a> {
    /// Bind the explanation to the exact observation that supplied it.
    fn new(observation: &'a BoundProviderEvent) -> Self {
        let failure_message = match &observation.event {
            ProviderEvent::Thread {
                event: crate::ThreadEvent::Error { message, .. },
                ..
            }
            | ProviderEvent::Turn {
                event: crate::TurnEvent::Error { message, .. },
                ..
            } => message.as_deref(),
            ProviderEvent::Turn {
                event: crate::TurnEvent::Completed(completed),
                ..
            } => completed.result().failure_message(),
            ProviderEvent::Provider { .. }
            | ProviderEvent::Thread { .. }
            | ProviderEvent::Turn { .. }
            | ProviderEvent::Item { .. }
            | ProviderEvent::Agent { .. } => None,
        };
        Self {
            observation,
            failure_message,
            native_tool_wait_offsets_ns: native_wait_offsets(&observation.event),
        }
    }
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
                crate::ToolItemEvent::TitleChanged(..) => "item.tool.title_changed",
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
            crate::AgentEvent::ThreadResolved { .. } => "agent.conversation_resolved",
            crate::AgentEvent::Lifecycle { event } => match event {
                crate::AgentLifecycleEvent::Started { .. } => "agent.lifecycle.started",
                crate::AgentLifecycleEvent::Updated { .. } => "agent.lifecycle.updated",
                crate::AgentLifecycleEvent::Finished { .. } => "agent.lifecycle.finished",
            },
        },
    }
}

fn native_wait_offset(at: Instant) -> Option<i64> {
    let origin = *NATIVE_WAIT_CLOCK;
    let nanoseconds = |duration: Duration| i64::try_from(duration.as_nanos()).ok();
    if at < origin {
        nanoseconds(origin.duration_since(at)).map(|value| -value)
    } else {
        nanoseconds(at.duration_since(origin))
    }
}

fn native_wait_instant(offset: i64) -> Option<Instant> {
    let duration = Duration::from_nanos(offset.unsigned_abs());
    if offset < 0 {
        NATIVE_WAIT_CLOCK.checked_sub(duration)
    } else {
        NATIVE_WAIT_CLOCK.checked_add(duration)
    }
}

fn native_wait_offsets(event: &ProviderEvent) -> Option<Vec<(i64, i64)>> {
    let ProviderEvent::Turn {
        event: crate::TurnEvent::Completed(completed),
        ..
    } = event
    else {
        return None;
    };
    completed
        .result()
        .native_tool_waits()?
        .iter()
        .map(|&(start, finish)| Some((native_wait_offset(start)?, native_wait_offset(finish)?)))
        .collect()
}

/// Restore the live failure and timing evidence carried outside durable event fields.
fn decode_envelope(value: ReceivedEnvelope) -> Result<BoundProviderEvent, EventSendError> {
    let ReceivedEnvelope {
        observation: mut envelope,
        failure_message,
        native_tool_wait_offsets_ns: offsets,
    } = value;
    if let Some(text) = failure_message {
        match &mut envelope.event {
            ProviderEvent::Thread {
                event: crate::ThreadEvent::Error { message, .. },
                ..
            }
            | ProviderEvent::Turn {
                event: crate::TurnEvent::Error { message, .. },
                ..
            } => {
                *message = Some(text);
            }
            ProviderEvent::Turn {
                event: crate::TurnEvent::Completed(completed),
                ..
            } => {
                completed.set_failure_message(text);
            }
            ProviderEvent::Provider { .. }
            | ProviderEvent::Thread { .. }
            | ProviderEvent::Turn { .. }
            | ProviderEvent::Item { .. }
            | ProviderEvent::Agent { .. } => {
                return Err(EventSendError::invalid_transport_data());
            }
        }
    }
    if let Some(offsets) = offsets {
        let ProviderEvent::Turn {
            event: crate::TurnEvent::Completed(ref mut completed),
            ..
        } = envelope.event
        else {
            return Err(EventSendError::invalid_transport_data());
        };
        let waits = offsets
            .into_iter()
            .map(|(start, finish)| {
                Some((native_wait_instant(start)?, native_wait_instant(finish)?))
            })
            .collect::<Option<Vec<_>>>()
            .ok_or_else(EventSendError::invalid_transport_data)?;
        completed.set_native_tool_waits(waits);
    }
    Ok(envelope)
}

#[derive(Clone)]
pub enum EventSendError {
    /// Preserve a native event failure across the bounded host queue.
    Execution(crate::lifecycle::ExecutionError),
    Closed,
    OwnershipMismatch {
        expected: Box<EventScope>,
        received: Box<EventScope>,
    },
    InvalidTransportData,
    /// Retain a transport or decoding error while keeping its external display generic.
    Transport(std::sync::Arc<dyn std::error::Error + Send + Sync>),
    IncompleteTransfer {
        received_parts: usize,
        expected_parts: usize,
        received_bytes: usize,
        expected_bytes: usize,
    },
    Empty,
}

impl fmt::Debug for EventSendError {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Execution(failure) => {
                formatter.debug_tuple("Observation").field(failure).finish()
            }
            Self::Closed => formatter.write_str("Closed"),
            Self::OwnershipMismatch { expected, received } => formatter
                .debug_struct("OwnershipMismatch")
                .field("expected", expected)
                .field("received", received)
                .finish(),
            Self::InvalidTransportData => formatter.write_str("InvalidTransportData"),
            Self::Transport(_) => formatter.write_str("Transport(<redacted source>)"),
            Self::IncompleteTransfer {
                received_parts,
                expected_parts,
                received_bytes,
                expected_bytes,
            } => formatter
                .debug_struct("IncompleteTransfer")
                .field("received_parts", received_parts)
                .field("expected_parts", expected_parts)
                .field("received_bytes", received_bytes)
                .field("expected_bytes", expected_bytes)
                .finish(),
            Self::Empty => formatter.write_str("Empty"),
        }
    }
}

impl EventSendError {
    /// Preserve a typed transport failure behind the safe generic display.
    pub fn transport(error: impl std::error::Error + Send + Sync + 'static) -> Self {
        Self::Transport(std::sync::Arc::new(error))
    }

    /// Create invalid transport evidence when no typed error object exists.
    pub fn invalid_transport_data() -> Self {
        Self::InvalidTransportData
    }

    fn queue(error: io::Error) -> Self {
        match error.kind() {
            io::ErrorKind::WouldBlock => Self::Empty,
            io::ErrorKind::UnexpectedEof | io::ErrorKind::BrokenPipe => Self::Closed,
            _ => Self::transport(error),
        }
    }
}

impl fmt::Display for EventSendError {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Execution(failure) => {
                write!(formatter, "provider observation failed: {failure}")
            }
            Self::Closed => formatter.write_str("provider event delivery closed"),
            Self::OwnershipMismatch { expected, received } => write!(
                formatter,
                "provider event crosses execution ownership: expected {expected:?}, received {received:?}"
            ),
            Self::InvalidTransportData => {
                formatter.write_str("invalid provider event transport data")
            }
            Self::Transport(_) => formatter.write_str("invalid provider event transport data"),
            Self::IncompleteTransfer {
                received_parts,
                expected_parts,
                received_bytes,
                expected_bytes,
            } => write!(
                formatter,
                "incomplete provider event transfer: {received_parts}/{expected_parts} parts and {received_bytes}/{expected_bytes} bytes"
            ),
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
            | Self::IncompleteTransfer { .. }
            | Self::Empty => None,
        }
    }
}

pub fn channel(
    binding_id: BindingId,
    scope: impl Into<EventScope>,
) -> (ProviderEventSink, ProviderEventStream) {
    let (sender, receiver) = outbound::channel();
    let failure = std::sync::Arc::new(std::sync::Mutex::new(None));
    let turns = Default::default();
    let published = Default::default();
    (
        ProviderEventSink {
            binding_id: binding_id.clone(),
            scope: scope.into(),
            sender,
            failure: failure.clone(),
            send_lock: Default::default(),
            published: std::sync::Arc::clone(&published),
            observer: Vec::new(),
            turns: std::sync::Arc::clone(&turns),
        },
        ProviderEventStream {
            binding_id: binding_id.clone(),
            input: EventReceiver {
                receiver,
                failure,
                transfer: None,
                binding_id,
                received: crate::EventSequence::default(),
            },
            pending: None,
            queued: None,
            deadline: tokio::time::Instant::now(),
            last_output_emission: None,
            deferred_error: None,
            turns,
            published,
        },
    )
}

impl ProviderEventSink {
    /// Get the binding generation that owns every event sent through this sink.
    pub fn binding_id(&self) -> &BindingId {
        &self.binding_id
    }

    /// Reject sends once this binding has failed or lost its sole receiver.
    pub fn check(&self) -> Result<(), EventSendError> {
        if let Some(error) = self
            .failure
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .clone()
        {
            return Err(error);
        }
        if self.sender.is_closed() {
            return Err(EventSendError::Closed);
        }
        Ok(())
    }

    /// Get the last published event sequence, even if the receiver has not read it yet.
    pub fn watermark(&self) -> crate::EventSequence {
        crate::EventSequence::new(self.published.load(std::sync::atomic::Ordering::Acquire))
    }

    /// Create the next envelope while holding the send lock.
    fn envelope(&self, event: ProviderEvent) -> Result<BoundProviderEvent, EventSendError> {
        let sequence = self
            .watermark()
            .successor()
            .ok_or(EventSendError::Execution(
                crate::ExecutionError::InvalidRequiredEvent,
            ))?;
        Ok(BoundProviderEvent {
            binding_id: self.binding_id.clone(),
            sequence,
            event,
        })
    }

    /// Attach a host observer to the same ordered event stream.
    pub fn with_observer(mut self, observer: std::sync::Arc<dyn EventObserver>) -> Self {
        self.observer.push(observer);
        self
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
    pub fn invocation_sink(
        &self,
        invocation: &InvocationScope,
    ) -> Result<Self, EventSendError> {
        self.bind_scope(EventScope::from(invocation.clone()))
    }

    /// Route host output for a retry within the same session and exchange.
    /// Native callbacks keep their original invocation scope.
    pub fn successor_invocation_sink(
        &self,
        invocation: &InvocationScope,
    ) -> Result<Self, EventSendError> {
        let original =
            self.scope
                .invocation()
                .ok_or_else(|| EventSendError::OwnershipMismatch {
                    expected: Box::new(self.scope.clone()),
                    received: Box::new(invocation.clone().into()),
                })?;
        if original.thread_id != invocation.thread_id
            || original.exchange_id != invocation.exchange_id
            || original.turn_id == invocation.turn_id
        {
            return Err(EventSendError::OwnershipMismatch {
                expected: Box::new(self.scope.clone()),
                received: Box::new(invocation.clone().into()),
            });
        }
        Ok(Self {
            scope: invocation.clone().into(),
            ..self.clone()
        })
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

    /// Fence connection-owned observation loss independently of any active turn or diagnostic capacity.
    pub async fn unavailable(&self, failure: crate::ProviderOperationError, message: Option<&str>) {
        self.fence_unavailable(
            failure,
            crate::ExecutionError::ResultUnconfirmed,
            message,
            None,
        );
    }

    /// Fence connection-owned observation loss with its known cause, so the first
    /// recorded failure reports what actually happened rather than a generic loss.
    pub async fn unavailable_because(
        &self,
        failure: crate::ProviderOperationError,
        observation: crate::ExecutionError,
    ) {
        self.fence_unavailable(failure, observation, None, None);
    }

    /// Fence idle native observation loss while preserving its exact first stream cause.
    pub async fn observation_unavailable(&self, observation: crate::ExecutionError) {
        let kind = observation.provider_kind();
        let failure = crate::ProviderOperationError::new(crate::ProviderOperation::TurnStart, kind)
            .at_phase(
                crate::ProviderPhase::Observation,
                crate::FailureDisposition::Invalidated,
            );
        self.fence_unavailable(failure, observation, None, None);
    }

    /// Attempt the availability notification without depending on transport capacity for fencing.
    fn fence_unavailable(
        &self,
        failure: crate::ProviderOperationError,
        observation: crate::ExecutionError,
        detail: Option<&str>,
        cause: Option<Box<ProviderError>>,
    ) {
        let message = crate::SanitizedMessage::new(
            detail
                .filter(|text| !text.trim().is_empty())
                .unwrap_or("Provider observation or foreground collection failed"),
        )
        .expect("a missing or blank message uses the nonempty fallback");
        let _ = self.send_immediately(
            ProviderEvent::Provider {
                event: crate::ProviderConnectionEvent::Unavailable(crate::ProviderUnavailable {
                    failure,
                    message,
                    cause,
                }),
            },
            SendContention::Report,
        );
        self.fail(EventSendError::Execution(observation));
    }

    /// Publish changes to the connection's capabilities.
    pub async fn capabilities_changed(
        &self,
        capabilities: crate::CapabilityManifest,
    ) -> Result<(), EventSendError> {
        self.send_wait(ProviderEvent::Provider {
            event: crate::ProviderConnectionEvent::CapabilitiesChanged(capabilities),
        })
        .await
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
        if !address.scope.matches_turn(&address.thread_id, &address.turn_id)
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
            let mut turns = self
                .turns
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner);
            let key = (address.thread_id.clone(), address.turn_id.clone());
            if turns.claimed.contains(&key)
                || turns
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
            turns
                .registered
                .insert(address.turn_id.clone(), address.clone());
            turns.claimed.insert(key);
        }
        Ok(TurnPublisher {
            sink,
            address,
            started: Default::default(),
            started_changed: Default::default(),
            start_published: Default::default(),
        })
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
        let mut turns = self
            .turns
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        match turns.registered.entry(address.turn_id.clone()) {
            std::collections::hash_map::Entry::Occupied(entry) if entry.get() != address => Err(
                EventSendError::Execution(crate::ExecutionError::ownership_conflict()),
            ),
            std::collections::hash_map::Entry::Occupied(_) => Ok(()),
            std::collections::hash_map::Entry::Vacant(entry) => {
                entry.insert(address.clone());
                Ok(())
            }
        }
    }

    fn validate_scope(&self, event: &ProviderEvent) -> Result<(), EventSendError> {
        if let Some(error) = self
            .failure
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .clone()
        {
            return Err(error);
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
        if turn.is_some_and(|turn| {
            self.turns
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
                .not_started
                .contains_key(turn)
        }) {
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

    /// Count repeated item events acknowledged without sending them again.
    pub fn identical_replay_count(&self) -> u64 {
        self.turns
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .identical_replays
    }

    /// Validate the event under the send lock and record the item state.
    /// Skip identical replays and late text deltas. A conflicting replay fails the stream.
    fn record_event(&self, event: &ProviderEvent) -> Result<bool, EventSendError> {
        self.validate_scope(event)?;
        if let ProviderEvent::Turn {
            thread_id,
            turn_id,
            event: crate::TurnEvent::Started(_),
        } = event
            && self
                .turns
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
                .closed
                .contains(&(thread_id.clone(), turn_id.clone()))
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
            let mut turns = self
                .turns
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner);
            let invalid =
                || EventSendError::Execution(crate::ExecutionError::ownership_conflict());
            let retired =
                || EventSendError::Execution(crate::ExecutionError::UnexpectedExecution);
            let key = (thread_id.clone(), turn_id.clone());
            let turn_completed = turns.closed.contains(&key);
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
                    let initial = ContentFingerprint::of(
                        &serde_json::to_vec(start).map_err(EventSendError::transport)?,
                    );
                    if let Some(previous) = turns.items.get(&address) {
                        if previous.kind != kind || previous.initial != initial {
                            return Err(invalid());
                        }
                        turns.identical_replays += 1;
                        return Ok(false);
                    }
                    if turn_completed {
                        return Err(retired());
                    }
                    turns.items.insert(
                        address,
                        ItemState {
                            kind,
                            initial,
                            terminal_digest: None,
                            background: false,
                            executing: false,
                            classification: match start {
                                crate::ItemStart::AgentMessage(start) => {
                                    Some(start.classification)
                                }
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
                    let item = turns.items.get_mut(&address).ok_or_else(invalid)?;
                    if !matches!(
                            item.kind,
                            ItemKind::UserMessage | ItemKind::AgentMessage | ItemKind::Reasoning
                        )
                    {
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
                    let item = turns.items.get_mut(&address).ok_or_else(invalid)?;
                    if !matches!(
                            item.kind,
                            ItemKind::CommandExecution | ItemKind::FileChange | ItemKind::ToolCall
                        )
                    {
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
                        | crate::ToolItemEvent::TitleChanged(_)
                        | crate::ToolItemEvent::Input(_)
                        | crate::ToolItemEvent::Output(_)
                        | crate::ToolItemEvent::Changes(_) => {}
                    }
                }
                crate::ItemEvent::Completed(finished_item) => {
                    let item = turns.items.get_mut(&address).ok_or_else(invalid)?;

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
                    let encoded = ContentFingerprint::of(
                        &serde_json::to_vec(finished_item).map_err(EventSendError::transport)?,
                    );
                    match &item.terminal_digest {
                        Some(previous) if previous != &encoded => return Err(invalid()),
                        Some(_) => {
                            turns.identical_replays += 1;
                            return Ok(false);
                        }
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

    async fn send_wait(&self, event: ProviderEvent) -> Result<(), EventSendError> {
        self.validate_scope(&event)
            .inspect_err(|error| self.fail(error.clone()))?;
        for observer in &self.observer {
            observer
                .before_send(&event)
                .inspect_err(|error| self.fail(error.clone()))?;
        }
        let _send_guard = self.send_lock.lock().await;
        if !self.record_event(&event).inspect_err(|error| self.fail(error.clone()))? {
            return Ok(());
        }
        self.send_encoded(event)
            .await
            .inspect_err(|error| self.fail(error.clone()))?;
        Ok(())
    }

    /// Send an event under the lock before advancing the published sequence.
    async fn send_encoded(&self, event: ProviderEvent) -> Result<(), EventSendError> {
        let event = self.envelope(event)?;
        self.send_payload(&QueueEnvelope::new(&event)).await?;
        if let ProviderEvent::Turn {
            thread_id,
            turn_id,
            event: crate::TurnEvent::Completed(_),
            ..
        } = &event.event
        {
            self.turns
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
                .closed
                .insert((thread_id.clone(), turn_id.clone()));
        }
        self.published
            .store(event.sequence.get(), std::sync::atomic::Ordering::Release);
        Ok(())
    }

    async fn send_payload(
        &self,
        payload: &impl serde::Serialize,
    ) -> Result<(), EventSendError> {
        let transfer = forge_protocol::transfer::JsonTransfer::new(payload)
            .map_err(|error| EventSendError::transport(self.sender.record_failure(error)))?;
        if transfer.total_bytes() < forge_protocol::MAX_FRAME_BYTES / 2 {
            self.sender
                .send_wait(payload)
                .await
                .map_err(EventSendError::queue)?;
        } else {
            for part in transfer {
                self.sender
                    .send_wait(EventPart {
                        forge_event_part: part,
                    })
                    .await
                    .map_err(EventSendError::queue)?;
            }
        }
        Ok(())
    }

    /// Publish a bounded envelope synchronously while preserving the same sequence protocol.
    fn send_immediate(&self, event: ProviderEvent) -> Result<(), EventSendError> {
        let mut event = self.envelope(event)?;
        if let ProviderEvent::Provider {
            event: crate::ProviderConnectionEvent::Unavailable(notice),
        } = &mut event.event
            && let Some(cause) = notice.cause.take()
        {
            self.turns
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
                .unavailable_causes
                .insert(event.sequence.get(), cause);
        }
        self.sender
            .send(QueueEnvelope::new(&event))
            .map_err(|error| {
                self.turns
                    .lock()
                    .unwrap_or_else(std::sync::PoisonError::into_inner)
                    .unavailable_causes
                    .remove(&event.sequence.get());
                // A full outbound queue loses this event. `queue` maps `WouldBlock` to the
                // receiver's `Empty`, which readers treat as an idle stream, so the
                // producer classifies exhausted capacity as observation overflow.
                if error.kind() == io::ErrorKind::WouldBlock {
                    EventSendError::Execution(crate::lifecycle::ExecutionError::EventStreamOverflow)
                } else {
                    EventSendError::queue(error)
                }
            })?;
        self.published
            .store(event.sequence.get(), std::sync::atomic::Ordering::Release);
        Ok(())
    }

    /// Send a native event immediately. A busy send lock means the stream lost an event.
    fn send(&self, event: ProviderEvent) -> Result<(), EventSendError> {
        self.send_immediately(event, SendContention::Fence)
    }

    /// Try the send lock without waiting. Use [`SendContention::Report`] for best-effort
    /// notices so lock contention cannot replace the original failure with an overflow.
    fn send_immediately(
        &self,
        event: ProviderEvent,
        contention: SendContention,
    ) -> Result<(), EventSendError> {
        self.validate_scope(&event)
            .inspect_err(|error| self.fail(error.clone()))?;
        let _send_guard = self.send_lock.try_lock().map_err(|_| {
            let error =
                EventSendError::Execution(crate::lifecycle::ExecutionError::EventStreamOverflow);
            if contention == SendContention::Fence {
                self.fail(error.clone());
            }
            error
        })?;
        if !self.record_event(&event).inspect_err(|error| self.fail(error.clone()))? {
            return Ok(());
        }
        for observer in &self.observer {
            observer
                .before_send(&event)
                .inspect_err(|error| self.fail(error.clone()))?;
        }
        self.send_immediate(event).inspect_err(|error| {
            if contention == SendContention::Fence {
                self.fail(error.clone());
            }
        })?;
        Ok(())
    }

    /// Record irreversible observation loss independently of ordinary queue capacity.
    pub fn fail(&self, error: EventSendError) {
        self.failure
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .get_or_insert(error.clone());
        self.sender.record_failure(io::Error::other(error));
        let changed = self
            .turns
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .resolution_changed
            .clone();
        changed.notify_waiters();
    }

    pub async fn failed(&self) -> EventSendError {
        let error = EventSendError::queue(self.sender.failed().await);
        self.failure
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .clone()
            .unwrap_or(error)
    }
}

impl EventReceiver {
    fn accept(&mut self, bytes: &[u8]) -> Result<Option<BoundProviderEvent>, EventSendError> {
        let frame: QueueFrame =
            serde_json::from_slice(bytes).map_err(EventSendError::transport)?;
        let part = match frame {
            QueueFrame::Part(EventPart { forge_event_part }) => forge_event_part,
            QueueFrame::Event(value) => {
                if let Some((sequence, count, bytes, payload)) = &self.transfer {
                    return Err(EventSendError::IncompleteTransfer {
                        received_parts: *sequence,
                        expected_parts: *count,
                        received_bytes: payload.len(),
                        expected_bytes: *bytes,
                    });
                }
                let event = decode_envelope(*value)?;
                return self.accept_envelope(event).map(Some);
            }
        };
        if part.part_count == 0
            || part.part_count > part.total_bytes
            || part.payload.is_empty()
            || part.payload.len() > forge_protocol::MAX_SNAPSHOT_PART_BYTES
        {
            return Err(EventSendError::invalid_transport_data());
        }
        let transfer = self
            .transfer
            .get_or_insert_with(|| (0, part.part_count, part.total_bytes, String::new()));
        if part.sequence != transfer.0
            || part.part_count != transfer.1
            || part.total_bytes != transfer.2
            || transfer
                .3
                .len()
                .checked_add(part.payload.len())
                .is_none_or(|length| length > transfer.2)
        {
            return Err(EventSendError::invalid_transport_data());
        }
        transfer.0 += 1;
        transfer.3.push_str(&part.payload);
        if transfer.0 != transfer.1 {
            return Ok(None);
        }
        let length = transfer.2;
        let received_parts = transfer.0;
        let expected_parts = transfer.1;
        let payload = std::mem::take(&mut transfer.3);
        self.transfer = None;
        if payload.len() != length {
            return Err(EventSendError::IncompleteTransfer {
                received_parts,
                expected_parts,
                received_bytes: payload.len(),
                expected_bytes: length,
            });
        }
        let value = serde_json::from_str(&payload).map_err(EventSendError::transport)?;
        let event = decode_envelope(value)?;
        self.accept_envelope(event).map(Some)
    }

    /// Reject foreign bindings and sequence gaps before exposing an event to the receiver.
    fn accept_envelope(
        &mut self,
        event: BoundProviderEvent,
    ) -> Result<BoundProviderEvent, EventSendError> {
        if event.binding_id != self.binding_id {
            return Err(EventSendError::Execution(
                crate::ExecutionError::ownership_conflict(),
            ));
        }
        if self.received.successor() != Some(event.sequence) {
            return Err(EventSendError::Execution(crate::ExecutionError::new(
                crate::ExecutionErrorKind::EventSequenceGap {
                    previous: self.received.get(),
                    received: event.sequence.get(),
                },
            )));
        }
        self.received = event.sequence;
        Ok(event)
    }

    fn closed(&self) -> Result<Option<BoundProviderEvent>, EventSendError> {
        if let Some((sequence, count, bytes, payload)) = &self.transfer {
            return Err(EventSendError::IncompleteTransfer {
                received_parts: *sequence,
                expected_parts: *count,
                received_bytes: payload.len(),
                expected_bytes: *bytes,
            });
        }
        Ok(None)
    }

    /// Restore the typed producer cause after the byte transport reports failure.
    fn failure(&self, error: EventSendError) -> EventSendError {
        self.failure
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .clone()
            .unwrap_or(error)
    }

    async fn receive(&mut self) -> Result<Option<BoundProviderEvent>, EventSendError> {
        loop {
            let frame = match self.receiver.try_drain() {
                Ok(frame) => Some(frame),
                Err(_) => match self.receiver.recv().await {
                    Ok(frame) => frame,
                    Err(error) => match self.receiver.try_drain() {
                        Ok(frame) => Some(frame),
                        Err(_) => return Err(self.failure(EventSendError::queue(error))),
                    },
                },
            };
            match frame {
                Some(frame) => {
                    if let Some(event) = self.accept(frame.bytes())? {
                        return Ok(Some(event));
                    }
                }
                None => return self.closed(),
            }
        }
    }

    fn try_receive(&mut self) -> Result<BoundProviderEvent, EventSendError> {
        loop {
            let frame = match self.receiver.try_drain() {
                Ok(frame) => frame,
                Err(error) => {
                    if let Err(failure) = self.receiver.check() {
                        return Err(self.failure(EventSendError::queue(failure)));
                    }
                    if error.kind() == io::ErrorKind::UnexpectedEof {
                        self.closed()?;
                    }
                    return Err(self.failure(EventSendError::queue(error)));
                }
            };
            if let Some(event) = self.accept(frame.bytes())? {
                return Ok(event);
            }
        }
    }
}

impl ProviderEventStream {
    /// Create a read-only view of original turn registrations that outlives this receiver.
    pub fn registrations(&self) -> TurnRegistrationReader {
        TurnRegistrationReader {
            turns: self.turns.clone(),
            published: self.published.clone(),
            failure: self.input.failure.clone(),
        }
    }
    /// Get the exact live generation whose events this stream consumes.
    pub fn binding_id(&self) -> &BindingId {
        &self.binding_id
    }

    pub fn try_next(&mut self) -> Result<Option<BoundProviderEvent>, EventSendError> {
        match self.try_recv() {
            Ok(event) => Ok(Some(event)),
            Err(EventSendError::Empty | EventSendError::Closed) => Ok(None),
            Err(error) => Err(error),
        }
    }

    pub fn check(&self) -> Result<(), EventSendError> {
        self.input
            .receiver
            .check()
            .map_err(|error| self.input.failure(EventSendError::queue(error)))
    }

    pub async fn recv(&mut self) -> Result<Option<BoundProviderEvent>, EventSendError> {
        if self.pending.is_none()
            && self.queued.is_none()
            && let Some(error) = self.deferred_error.take()
        {
            return Err(error);
        }
        if self.pending.is_none() {
            self.pending = match self.queued.take() {
                Some(event) => Some(event),
                None => self.input.receive().await?,
            };
            // The first delta of a burst leaves at once. Later deltas merge until one window has
            // passed since the previous emission, so a burst still publishes at most once a window.
            let now = tokio::time::Instant::now();
            self.deadline = self
                .last_output_emission
                .map_or(now, |emitted| (emitted + OUTPUT_WINDOW).max(now));
        }
        while let Some(pending) = self.pending.as_mut() {
            if !batchable(&pending.event) || output_bytes(&pending.event) >= 64 * 1024 {
                break;
            }
            let event = match tokio::time::timeout_at(self.deadline, self.input.receive()).await {
                Err(_) | Ok(Ok(None)) => break,
                Ok(Err(error)) => {
                    self.deferred_error = Some(error);
                    break;
                }
                Ok(Ok(Some(event))) => event,
            };
            if !merge_output(&mut pending.event, &event.event) {
                self.queued = Some(event);
                break;
            }
            pending.sequence = event.sequence;
        }
        if self
            .pending
            .as_ref()
            .is_some_and(|pending| batchable(&pending.event))
        {
            self.last_output_emission = Some(tokio::time::Instant::now());
        }
        Ok(self.pending.take().map(|event| self.restore_cause(event)))
    }

    fn restore_cause(&self, mut event: BoundProviderEvent) -> BoundProviderEvent {
        if let ProviderEvent::Provider {
            event: crate::ProviderConnectionEvent::Unavailable(notice),
        } = &mut event.event
        {
            notice.cause = self
                .turns
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
                .unavailable_causes
                .remove(&event.sequence.get());
        }
        event
    }

    pub fn try_recv(&mut self) -> Result<BoundProviderEvent, EventSendError> {
        if self.pending.is_none()
            && self.queued.is_none()
            && let Some(error) = self.deferred_error.take()
        {
            return Err(error);
        }
        let mut event = match self.pending.take().or_else(|| self.queued.take()) {
            Some(event) => event,
            None => self.input.try_receive()?,
        };
        while batchable(&event.event) && output_bytes(&event.event) < 64 * 1024 {
            let next = match self.input.try_receive() {
                Ok(event) => event,
                Err(EventSendError::Empty | EventSendError::Closed) => break,
                Err(error) => {
                    self.deferred_error = Some(error);
                    break;
                }
            };
            if !merge_output(&mut event.event, &next.event) {
                self.queued = Some(next);
                break;
            }
            event.sequence = next.sequence;
        }
        Ok(self.restore_cause(event))
    }
}

/// How long output deltas for one item merge before the stream emits them.
const OUTPUT_WINDOW: Duration = Duration::from_millis(16);

impl ProviderEvent {
    /// Report whether this event only appends message or tool output text.
    pub fn is_output_delta(&self) -> bool {
        batchable(self)
    }

    /// Report the UTF-8 length of this output delta's text, or `None` for any other event.
    ///
    /// Diagnostics record this length to measure delta batching without recording the text.
    pub fn output_delta_bytes(&self) -> Option<usize> {
        output_text(self).map(str::len)
    }

    /// Append `following` to this output delta when both extend the same item.
    ///
    /// Returns `false` and leaves both events unchanged when they are not adjacent output for one
    /// thread, turn, and item, or when the merged text would pass the 64 KiB merge boundary.
    pub fn coalesce_output(&mut self, following: &ProviderEvent) -> bool {
        merge_output(self, following)
    }
}

fn batchable(event: &ProviderEvent) -> bool {
    output_text(event).is_some()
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
    if output_bytes(pending).saturating_add(output_bytes(event)) > 64 * 1024 {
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

pub async fn failed(sink: Option<&ProviderEventSink>) -> EventSendError {
    match sink {
        Some(sink) => sink.failed().await,
        None => std::future::pending().await,
    }
}

/// Check host policy before a provider event enters the queue.
pub trait EventObserver: Send + Sync {
    /// Inspect the event before sending it.
    fn before_send(&self, _event: &ProviderEvent) -> Result<(), EventSendError> {
        Ok(())
    }
}

/// Read immutable native turn registrations independently of the sole event receiver.
#[derive(Clone)]
pub struct TurnRegistrationReader {
    turns: std::sync::Arc<std::sync::Mutex<TurnRegistry>>,
    published: std::sync::Arc<std::sync::atomic::AtomicU64>,
    failure: std::sync::Arc<std::sync::Mutex<Option<EventSendError>>>,
}

impl TurnRegistrationReader {
    /// Get the last published sequence before looking up a turn.
    pub fn watermark(&self) -> crate::EventSequence {
        crate::EventSequence::new(self.published.load(std::sync::atomic::Ordering::Acquire))
    }

    /// Report whether a registered turn names this thread, without selecting any turn.
    pub fn thread_registered(&self, thread_id: &crate::ThreadId) -> bool {
        self.turns
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .registered
            .values()
            .any(|address| &address.thread_id == thread_id)
    }

    /// Get a definitive no-start operation error retained after successful native collection.
    pub fn not_started_error(&self, turn_id: &crate::TurnId) -> Option<ProviderError> {
        self.turns
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .not_started
            .get(turn_id)
            .cloned()
    }

    /// Observe the original runner's start or collected no-start result after an operation waiter expires.
    pub async fn start_result(&self, turn_id: &crate::TurnId) -> Result<(), ProviderError> {
        let changed = {
            let turns = self
                .turns
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner);
            if !turns.registered.contains_key(turn_id) {
                return Err(crate::ProviderOperationError::new(
                    crate::ProviderOperation::TurnStart,
                    crate::ProviderErrorKind::WrongInvocation,
                )
                .into());
            }
            turns.resolution_changed.clone()
        };
        loop {
            let notified = changed.notified();
            tokio::pin!(notified);
            notified.as_mut().enable();
            {
                let turns = self
                    .turns
                    .lock()
                    .unwrap_or_else(std::sync::PoisonError::into_inner);
                if let Some(error) = turns.not_started.get(turn_id) {
                    return Err(error.clone());
                }
                if let Some(address) = turns.registered.get(turn_id)
                    && turns
                        .started
                        .contains(&(address.thread_id.clone(), address.turn_id.clone()))
                {
                    return Ok(());
                }
            }
            if let Some(error) = self
                .failure
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
                .clone()
            {
                return Err(error.into());
            }
            notified.await;
        }
    }

    /// Get the original turn address even after the active turn changes.
    pub fn registered_turn(&self, turn_id: &crate::TurnId) -> Option<crate::TurnAddress> {
        self.turns
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .registered
            .get(turn_id)
            .cloned()
    }
}

/// Publish native activity without ending a turn or sending host notifications.
///
/// Only the turn publisher can report the final result.
/// ```compile_fail
/// use forge_provider_api::{AdapterActivityWriter, CompletedTurn, ProviderEvent, ThreadId, TurnId, TurnEvent};
/// fn finish(writer: &AdapterActivityWriter, thread_id: ThreadId, turn_id: TurnId, completed: CompletedTurn) {
///     writer.send(ProviderEvent::Turn { thread_id, turn_id, event: TurnEvent::Completed(completed) }).unwrap();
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
    /// Get the final successfully published event position.
    pub fn watermark(&self) -> crate::EventSequence {
        self.sink.watermark()
    }
    /// Bind connection observations to one original admitted turn.
    pub fn invocation_writer(&self, scope: &InvocationScope) -> Result<Self, EventSendError> {
        Ok(Self {
            sink: self.sink.invocation_sink(scope)?,
        })
    }
    /// Bind child activity to the registered native turn.
    pub fn register_child_turn(
        &self,
        address: crate::TurnAddress,
    ) -> Result<Self, EventSendError> {
        if !address
            .scope
            .thread_id
            .shares_namespace(self.sink.scope.thread_id())
            || !address.scope.matches_turn(&address.thread_id, &address.turn_id)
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
    /// Publish permitted activity while waiting for bounded transport capacity.
    pub async fn send_wait(
        &self,
        activity: crate::AdapterActivity,
    ) -> Result<(), EventSendError> {
        let event = activity.into();
        self.sink
            .validate_scope(&event)
            .inspect_err(|error| self.sink.fail(error.clone()))?;
        match self.retain_prestart_model(event) {
            Some(event) => self.sink.send_wait(event).await,
            None => Ok(()),
        }
    }
    /// Publish permitted activity without waiting for bounded capacity.
    pub fn send(&self, activity: crate::AdapterActivity) -> Result<(), EventSendError> {
        let event = activity.into();
        self.sink
            .validate_scope(&event)
            .inspect_err(|error| self.sink.fail(error.clone()))?;
        match self.retain_prestart_model(event) {
            Some(event) => self.sink.send(event),
            None => Ok(()),
        }
    }
    /// Retain only positively correlated model metadata until its native turn has started.
    fn retain_prestart_model(&self, event: ProviderEvent) -> Option<ProviderEvent> {
        if let ProviderEvent::Turn {
            thread_id,
            turn_id,
            event: crate::TurnEvent::ModelResolved(model),
        } = event
        {
            let mut turns = self
                .sink
                .turns
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner);
            let key = (thread_id.clone(), turn_id.clone());
            if !turns.started.contains(&key) {
                turns.pending_models.entry(key).or_default().push(model);
                return None;
            }
            return Some(ProviderEvent::Turn {
                thread_id,
                turn_id,
                event: crate::TurnEvent::ModelResolved(model),
            });
        }
        Some(event)
    }
    /// Record the first observation failure independently of transport capacity.
    pub fn fail(&self, error: EventSendError) {
        self.sink.fail(error);
    }
    /// Await the first retained observation failure.
    pub async fn failed(&self) -> EventSendError {
        self.sink.failed().await
    }
}

/// Own lifecycle publication for one claimed turn on behalf of the provider runtime's runner.
pub struct TurnPublisher {
    sink: ProviderEventSink,
    address: crate::TurnAddress,
    started: std::sync::Arc<tokio::sync::Mutex<Option<i64>>>,
    started_changed: std::sync::Arc<tokio::sync::Notify>,
    start_published: std::sync::Arc<std::sync::atomic::AtomicBool>,
}

/// Report a native start without gaining permission to end the turn.
#[derive(Clone)]
pub struct NativeTurnStart {
    sink: ProviderEventSink,
    address: crate::TurnAddress,
    started: std::sync::Arc<tokio::sync::Mutex<Option<i64>>>,
    started_changed: std::sync::Arc<tokio::sync::Notify>,
    start_published: std::sync::Arc<std::sync::atomic::AtomicBool>,
}

impl TurnPublisher {
    /// Create the adapter's restricted positive-start capability.
    pub fn start_handle(&self) -> NativeTurnStart {
        NativeTurnStart {
            sink: self.sink.clone(),
            address: self.address.clone(),
            started: self.started.clone(),
            started_changed: self.started_changed.clone(),
            start_published: self.start_published.clone(),
        }
    }
    /// Check whether positively attributed native work began.
    pub async fn has_started(&self) -> bool {
        self.start_published.load(std::sync::atomic::Ordering::Acquire)
    }
    /// Seal foreground activity at the native boundary before resource collection can wait.
    pub async fn native_ended(&self) {
        let _send_guard = self.sink.send_lock.lock().await;
        self.sink
            .turns
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .closed
            .insert((self.address.thread_id.clone(), self.address.turn_id.clone()));
    }

    /// Publish one collected native result without changing its outcome.
    pub async fn completed(
        self,
        result: crate::TurnResult,
        collected_at_ms: i64,
    ) -> Result<crate::CompletedTurn, ProviderError> {
        let valid_timestamp = self
            .started
            .lock()
            .await
            .is_some_and(|started| result.completed_at_ms() >= started);
        if !self.has_started().await || !valid_timestamp {
            let failure = crate::ProviderOperationError::new(
                crate::ProviderOperation::TurnStart,
                crate::ProviderErrorKind::Protocol,
            )
            .at_phase(
                crate::ProviderPhase::Observation,
                crate::FailureDisposition::Invalidated,
            );
            self.sink.unavailable(failure, None).await;
            return Err(failure.into());
        }
        let completed = crate::CompletedTurn::new(result, collected_at_ms);
        self.sink
            .send_wait(ProviderEvent::Turn {
                thread_id: self.address.thread_id,
                turn_id: self.address.turn_id,
                event: crate::TurnEvent::Completed(completed.clone()),
            })
            .await?;
        Ok(completed)
    }
    /// Record that the native call never started, without sending a turn result.
    pub fn not_started(self, error: ProviderError) {
        if self.start_published.load(std::sync::atomic::Ordering::Acquire) {
            return;
        }
        let changed = {
            let mut turns = self
                .sink
                .turns
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner);
            turns
                .pending_models
                .remove(&(self.address.thread_id, self.address.turn_id.clone()));
            turns
                .not_started
                .entry(self.address.turn_id)
                .or_insert(error);
            turns.resolution_changed.clone()
        };
        changed.notify_waiters();
    }

    /// Fence the original connection while preserving the operation's first failure.
    pub async fn unavailable(&self, failure: crate::ProviderOperationError, message: Option<&str>) {
        self.sink.unavailable(failure, message).await;
    }

    /// Retain the complete operation error across the live observation boundary.
    pub async fn unavailable_with_cause(
        &self,
        failure: crate::ProviderOperationError,
        cause: &ProviderError,
    ) {
        let observation = match cause.primary_cause().outcome() {
            ProviderError::Execution(observation) => observation.clone(),
            _ => crate::ExecutionError::ResultUnconfirmed,
        };
        let detail = cause
            .message()
            .map(str::to_owned)
            .unwrap_or_else(|| cause.to_string());
        self.sink.fence_unavailable(
            failure,
            observation,
            Some(&detail),
            Some(Box::new(cause.clone())),
        );
    }
}

impl NativeTurnStart {
    /// Get whether positive native start has crossed its ordered publication boundary.
    pub fn is_started(&self) -> bool {
        self.start_published.load(std::sync::atomic::Ordering::Acquire)
    }

    /// Wait for positive native start without changing input acceptance or owning cancellation.
    pub async fn wait_started(&self) {
        loop {
            let changed = self.started_changed.notified();
            tokio::pin!(changed);
            changed.as_mut().enable();
            if self.is_started() {
                return;
            }
            changed.await;
        }
    }

    /// Publish the first positive start once, preserving its original native timestamp.
    pub async fn publish_started(&self, started_at_ms: i64) -> Result<(), ProviderError> {
        self.publish_start(crate::turn::TurnStarted::new(started_at_ms))
            .await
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
        .await
    }

    async fn publish_start(
        &self,
        observation: crate::turn::TurnStarted,
    ) -> Result<(), ProviderError> {
        let mut started = self.started.lock().await;
        if started.is_some() {
            return Ok(());
        }
        let _send_guard = self.sink.send_lock.lock().await;
        let started_at_ms = observation.started_at_ms;
        let event = ProviderEvent::Turn {
            thread_id: self.address.thread_id.clone(),
            turn_id: self.address.turn_id.clone(),
            event: crate::TurnEvent::Started(observation),
        };
        self.sink.record_event(&event)?;
        for observer in &self.sink.observer {
            observer.before_send(&event)?;
        }
        self.sink
            .send_encoded(event)
            .await
            .inspect_err(|error| self.sink.fail(error.clone()))?;
        *started = Some(started_at_ms);
        self.start_published
            .store(true, std::sync::atomic::Ordering::Release);
        self.started_changed.notify_waiters();
        let (pending_model, resolution_changed) = {
            let mut turns = self
                .sink
                .turns
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner);
            let key = (self.address.thread_id.clone(), self.address.turn_id.clone());
            turns.started.insert(key.clone());
            let pending = turns.pending_models.remove(&key);
            (pending, turns.resolution_changed.clone())
        };
        resolution_changed.notify_waiters();
        for model in pending_model.unwrap_or_default() {
            let event = ProviderEvent::Turn {
                thread_id: self.address.thread_id.clone(),
                turn_id: self.address.turn_id.clone(),
                event: crate::TurnEvent::ModelResolved(model),
            };
            for observer in &self.sink.observer {
                observer.before_send(&event)?;
            }
            self.sink
                .send_encoded(event)
                .await
                .inspect_err(|error| self.sink.fail(error.clone()))?;
        }
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Only the decoder can receive an incomplete multipart transfer between valid frames.
    #[tokio::test]
    async fn multipart_receiver_preserves_event_order_and_rejects_a_gap() {
        let scope = InvocationScope::new(crate::testing::root_thread("owner"), "exchange");
        let thread_id = scope.thread_id.clone();
        let (_, mut stream) = channel(BindingId::new("binding").unwrap(), scope);
        let observation = |sequence| BoundProviderEvent {
            binding_id: BindingId::new("binding").unwrap(),
            sequence: crate::EventSequence::new(sequence),
            event: ProviderEvent::Thread {
                thread_id: thread_id.clone(),
                event: crate::ThreadEvent::IdentityResolved(
                    crate::ProviderSessionId::try_from("earlier-€").unwrap(),
                ),
            },
        };
        let encoded = serde_json::to_string(&observation(1)).unwrap();
        let split = encoded.find('€').unwrap();
        let part = |sequence, payload: &str| {
            serde_json::to_vec(&EventPart {
                forge_event_part: forge_protocol::transfer::JsonPart {
                    sequence,
                    part_count: 2,
                    total_bytes: encoded.len(),
                    payload: payload.into(),
                },
            })
            .unwrap()
        };
        let first = part(0, &encoded[..split]);
        let second = part(1, &encoded[split..]);
        assert!(stream.input.accept(&first).unwrap().is_none());
        assert!(matches!(
            stream
                .input
                .accept(&serde_json::to_vec(&observation(2)).unwrap()),
            Err(EventSendError::IncompleteTransfer {
                received_parts: 1,
                ..
            })
        ));
        let received = stream.input.accept(&second).unwrap().unwrap();
        assert_eq!(serde_json::to_string(&received).unwrap(), encoded);
        assert_eq!(
            stream
                .input
                .accept(&serde_json::to_vec(&observation(2)).unwrap())
                .unwrap()
                .unwrap()
                .sequence,
            crate::EventSequence::new(2)
        );
    }
}
