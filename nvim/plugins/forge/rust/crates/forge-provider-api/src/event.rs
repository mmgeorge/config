//! Typed observations from one ordered native provider connection.
use crate::*;
use serde::{Deserialize, Serialize};

/// Bind a normalized observation to its original connection and stream position.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct BoundProviderEvent {
    pub binding_id: BindingId,
    pub sequence: EventSequence,
    pub event: ProviderEvent,
}

/// Carry notifications whose ownership is resolved by the binding registry.
#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum ProviderEvent {
    Provider {
        event: ProviderConnectionEvent,
    },
    Thread {
        thread_id: ThreadId,
        event: ThreadEvent,
    },
    Turn {
        thread_id: ThreadId,
        turn_id: TurnId,
        event: TurnEvent,
    },
    Item {
        thread_id: ThreadId,
        turn_id: TurnId,
        item_id: ItemId,
        event: crate::message::ItemEvent,
    },
    Agent {
        agent_id: AgentId,
        event: crate::agent::AgentEvent,
    },
}

/// Report effective connection support and availability.
#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(tag = "kind", content = "value", rename_all = "snake_case")]
pub enum ProviderConnectionEvent {
    CapabilitiesChanged(crate::capability::CapabilityManifest),
    Warning(ProviderWarning),
    Unavailable(ProviderUnavailable),
}

/// Observe thread metadata independently of response-cycle completion.
#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(tag = "kind", content = "value", rename_all = "snake_case")]
pub enum ThreadEvent {
    Error {
        error: ProviderFailure,
        /// Live explanation scoped to this thread notification.
        #[serde(skip)]
        message: Option<String>,
    },
    IdentityResolved(ProviderSessionId),
    ContextUsage(crate::context::ContextUsage),
    TerminalsUpdated(Result<crate::terminal::TerminalInventory, ProviderFailure>),
    /// Report context compaction with its native turn owner when the provider supplies one.
    CompactionUpdated {
        /// Keep session operations and uncorrelated observations scoped to the thread.
        #[serde(default, skip_serializing_if = "Option::is_none")]
        turn_id: Option<TurnId>,
        /// Carry the original compaction lifecycle and result.
        #[serde(flatten)]
        compaction: Box<crate::compaction::Compaction>,
    },
}

impl ThreadEvent {
    /// Report compaction that has no admitted turn owner.
    pub fn compaction_updated(compaction: crate::compaction::Compaction) -> Self {
        Self::CompactionUpdated {
            turn_id: None,
            compaction: Box::new(compaction),
        }
    }
}

/// Permit native activity without completion or host-policy publication authority.
#[derive(Clone, Debug)]
pub enum AdapterActivity {
    Thread {
        thread_id: ThreadId,
        event: ThreadEvent,
    },
    Turn {
        thread_id: ThreadId,
        turn_id: TurnId,
        event: TurnMetadataEvent,
    },
    Item {
        thread_id: ThreadId,
        turn_id: TurnId,
        item_id: ItemId,
        event: crate::message::ItemEvent,
    },
    Agent {
        agent_id: AgentId,
        event: crate::agent::AgentEvent,
    },
    Warning(ProviderWarning),
}

impl AdapterActivity {
    /// Report where the model reads an input that Forge already submitted: its consumption.
    ///
    /// Consumption is separate from acceptance. Acceptance (`InputReceipt::record_accepted`, and
    /// the value `Provider::turn_steer` returns) proves the provider took the input and moves it
    /// into its turn's history. Consumption places the input's user message in the transcript at
    /// this point of the stream. Send it on the invocation that carried the input, before the
    /// output that answers it; it may arrive before acceptance. Until it arrives, a steer stays in
    /// the status view, and a turn that settles without it shows the steer as unconfirmed.
    ///
    /// `text` is Forge's own copy of the input, not a provider echo, and `item_id` is the
    /// adapter's stable identity for the message. The result is the message's start and its
    /// completed snapshot, in order. See "Acceptance and consumption" in
    /// `nvim/plugins/forge/contributing/provider-submissions.md`.
    pub fn input_consumed(
        thread_id: &ThreadId,
        turn_id: &TurnId,
        item_id: &ItemId,
        submission_id: SubmissionId,
        text: String,
    ) -> [Self; 2] {
        let item = |event| Self::Item {
            thread_id: thread_id.clone(),
            turn_id: turn_id.clone(),
            item_id: item_id.clone(),
            event,
        };
        [
            item(crate::message::ItemEvent::Started(
                crate::message::ItemStart::UserMessage(crate::message::UserMessageStart {
                    text: text.clone(),
                    submission_id: Some(submission_id),
                }),
            )),
            item(crate::message::ItemEvent::Completed(
                crate::message::ItemCompletion::UserMessage(crate::message::MessageCompletion {
                    text: std::sync::Arc::new(text),
                    outcome: crate::message::MessageOutcome::Completed,
                }),
            )),
        ]
    }

    /// Report an assistant message whose final text is known when it is first observed.
    ///
    /// The result is the message's start and its completed snapshot, in order. A message that
    /// streams deltas starts and completes separately instead.
    pub fn complete_agent_message(
        thread_id: &ThreadId,
        turn_id: &TurnId,
        item_id: &ItemId,
        start: crate::message::AgentMessageStart,
        completion: crate::message::MessageCompletion,
    ) -> [Self; 2] {
        let item = |event| Self::Item {
            thread_id: thread_id.clone(),
            turn_id: turn_id.clone(),
            item_id: item_id.clone(),
            event,
        };
        [
            item(crate::message::ItemEvent::Started(
                crate::message::ItemStart::AgentMessage(start),
            )),
            item(crate::message::ItemEvent::Completed(
                crate::message::ItemCompletion::AgentMessage(completion),
            )),
        ]
    }
}

/// Permit turn metadata while reserving start and completion for the retained runner.
#[derive(Clone, Debug)]
pub enum TurnMetadataEvent {
    /// Show a transient pause until progress resumes or the turn ends.
    Status(Option<SanitizedMessage>),
    Error {
        error: ProviderFailure,
        /// Live explanation scoped to this turn notification.
        message: Option<String>,
    },
    ModelResolved(crate::model::ResolvedModel),
    Usage(TurnUsageReport),
    /// Request a fresh read of the binding's todos.
    TodosChanged,
    /// Report instruction content positively read by this provider turn.
    InstructionRead(InstructionRead),
}

/// Identify an instruction file whose contents entered provider context.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct InstructionRead {
    /// Preserve the complete source path for navigation and attribution.
    pub path: String,
    /// Display the source filename without its containing directories.
    pub file_name: String,
}

impl From<AdapterActivity> for ProviderEvent {
    /// Normalize the closed activity vocabulary without creating lifecycle authority.
    fn from(activity: AdapterActivity) -> Self {
        match activity {
            AdapterActivity::Thread { thread_id, event } => Self::Thread { thread_id, event },
            AdapterActivity::Turn {
                thread_id,
                turn_id,
                event,
            } => Self::Turn {
                thread_id,
                turn_id,
                event: match event {
                    TurnMetadataEvent::Status(message) => TurnEvent::Status(message),
                    TurnMetadataEvent::Error { error, message } => {
                        TurnEvent::Error { error, message }
                    }
                    TurnMetadataEvent::ModelResolved(model) => TurnEvent::ModelResolved(model),
                    TurnMetadataEvent::Usage(usage) => TurnEvent::Usage(usage),
                    TurnMetadataEvent::TodosChanged => TurnEvent::TodosChanged,
                    TurnMetadataEvent::InstructionRead(read) => TurnEvent::InstructionRead(read),
                },
            },
            AdapterActivity::Item {
                thread_id,
                turn_id,
                item_id,
                event,
            } => Self::Item {
                thread_id,
                turn_id,
                item_id,
                event,
            },
            AdapterActivity::Agent { agent_id, event } => Self::Agent { agent_id, event },
            AdapterActivity::Warning(warning) => Self::Provider {
                event: ProviderConnectionEvent::Warning(warning),
            },
        }
    }
}

/// Identify the exact object affected by a recoverable warning.
#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum WarningScope {
    Provider,
    Thread {
        thread_id: ThreadId,
    },
    Turn {
        thread_id: ThreadId,
        turn_id: TurnId,
    },
    Item {
        thread_id: ThreadId,
        turn_id: TurnId,
        item_id: ItemId,
    },
    Agent {
        agent_id: AgentId,
    },
    Operation {
        operation_id: OperationId,
    },
}

/// Classify recoverable native limitations without implying turn failure.
#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum ProviderWarningKind {
    /// Preserve a message whose native phase cannot be mapped to a known display role.
    UnsupportedMessageClassification,
    /// Some optional tool description is missing, but required execution evidence remains valid.
    IncompleteToolMetadata,
    /// Some reported diff metadata is unavailable without implying that no file changed.
    IncompleteFileChangeMetadata,
    /// Optional compaction summary or metrics are missing while its known state remains visible.
    IncompleteCompactionMetadata,
    /// Report a classified native notice that does not itself establish turn failure.
    NativeNotice { category: ProviderFailureKind },
    /// A native notification outside the adapter's mapping was observed and not applied.
    UnsupportedNativeEvent,
}

/// Select how the editor presents a notice independently of turn success.
#[derive(Clone, Copy, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum ProviderNoticeSeverity {
    Info,
    #[default]
    Warning,
    Error,
}

/// Explain a nonfatal limitation at its original scope.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct ProviderWarning {
    #[serde(default)]
    pub severity: ProviderNoticeSeverity,
    pub scope: WarningScope,
    pub kind: ProviderWarningKind,
    pub message: SanitizedMessage,
}

/// Fence an unusable connection without manufacturing a completed turn.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct ProviderUnavailable {
    pub failure: ProviderFailure,
    pub message: SanitizedMessage,
    /// Preserve the native cause for the live owner without serializing private evidence.
    #[serde(skip)]
    pub cause: Option<Box<crate::ProviderError>>,
}

impl ProviderEvent {
    /// Get a native timestamp when this observation carries one.
    pub fn observed_at_ms(&self, fallback: i64) -> i64 {
        match self {
            Self::Turn {
                event: TurnEvent::Started(started),
                ..
            } => started.started_at_ms,
            Self::Turn {
                event: TurnEvent::Completed(completed),
                ..
            } => completed.result().completed_at_ms(),
            Self::Turn {
                event: TurnEvent::Usage(usage),
                ..
            } => *usage.observed_at_ms(),
            Self::Provider { .. }
            | Self::Thread { .. }
            | Self::Turn { .. }
            | Self::Item { .. }
            | Self::Agent { .. } => fallback,
        }
    }
}

/// Represent the provider label and configured default displayed by the host.
#[derive(Clone, Debug, Default, Deserialize, Serialize, Eq, PartialEq)]
pub struct ProviderRuntime {
    pub provider: String,
    pub model: Option<String>,
}
