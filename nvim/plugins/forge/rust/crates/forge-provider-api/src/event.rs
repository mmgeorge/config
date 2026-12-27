//! Typed observations from one ordered native provider connection.
use crate::{
    AgentId, BindingId, EventSequence, InvocationScope, ItemId, OperationId, ProviderErrorKind,
    ProviderOperationError, ProviderSessionId, SanitizedMessage, SubmissionId, ThreadId, TurnId,
    TextUpdate, TurnUsageReport,
};
use serde::{Deserialize, Serialize};

/// Identify the binding, turn or session operation that produced an event.
#[derive(Clone, Debug, Deserialize, Eq, Hash, PartialEq, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum EventScope {
    /// Observe a retained live binding without inventing an invocation or mutation operation.
    Binding {
        /// Thread associated with the stream's binding.
        thread_id: ThreadId,
    },
    Invocation {
        invocation: InvocationScope,
    },
    SessionOperation {
        thread_id: ThreadId,
        operation_id: OperationId,
    },
}

impl EventScope {
    /// Get the host thread that owns this scope.
    pub fn thread_id(&self) -> &ThreadId {
        match self {
            Self::Invocation { invocation } => &invocation.thread_id,
            Self::Binding { thread_id } | Self::SessionOperation { thread_id, .. } => thread_id,
        }
    }

    /// Get the invocation when the event belongs to a turn.
    pub fn invocation(&self) -> Option<&InvocationScope> {
        match self {
            Self::Invocation { invocation } => Some(invocation),
            Self::Binding { .. } | Self::SessionOperation { .. } => None,
        }
    }
}

impl From<InvocationScope> for EventScope {
    fn from(invocation: InvocationScope) -> Self {
        Self::Invocation { invocation }
    }
}

/// Bind a normalized observation to its original connection and stream position.
#[derive(Clone, Debug)]
pub struct BoundProviderEvent {
    pub binding_id: BindingId,
    pub sequence: EventSequence,
    pub event: ProviderEvent,
}

/// Carry notifications whose ownership is resolved by the binding registry.
#[derive(Clone, Debug)]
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
#[derive(Clone, Debug)]
pub enum ProviderConnectionEvent {
    CapabilitiesChanged(crate::capability::CapabilityManifest),
    Warning(ProviderWarning),
    Unavailable(ProviderUnavailable),
}

/// Observe thread metadata independently of response-cycle completion.
#[derive(Clone, Debug)]
pub enum ThreadEvent {
    Error {
        error: ProviderOperationError,
        /// Live explanation scoped to this thread notification.
        message: Option<String>,
    },
    IdentityResolved(ProviderSessionId),
    ContextUsage(crate::context::ContextUsage),
    TerminalsUpdated(Result<crate::terminal::TerminalInventory, ProviderOperationError>),
    /// Report context compaction with its native turn owner when the provider supplies one.
    CompactionUpdated {
        /// Keep session operations and uncorrelated observations scoped to the thread.
        turn_id: Option<TurnId>,
        /// Carry the original compaction lifecycle and result.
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

/// Report turn lifecycle and metadata changes.
#[derive(Clone, Debug)]
pub enum TurnEvent {
    /// Replace or clear the live status without changing the turn outcome.
    Status(Option<SanitizedMessage>),
    /// Publish the retained result after provider-owned turn cleanup succeeds.
    Completed(crate::CompletedTurn),
    /// Observe native failure explicitly correlated to this turn without completing it.
    Error {
        error: ProviderOperationError,
        /// Live explanation scoped to this turn notification.
        message: Option<String>,
    },
    /// Request a fresh read of the binding's todos.
    TodosChanged,
    Started(crate::turn::TurnStarted),
    /// Report identified accounting without ending the turn.
    Usage(TurnUsageReport),
    /// Preserve the positively confirmed model for this response cycle.
    ModelResolved(crate::model::ResolvedModel),
    /// Retain a confirmed instruction read under its original turn.
    InstructionRead(InstructionRead),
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
                crate::message::FinishedItem::UserMessage(crate::message::MessageSnapshot {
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
        message: crate::message::MessageSnapshot,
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
                crate::message::FinishedItem::AgentMessage(message),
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
        error: ProviderOperationError,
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
#[derive(Clone, Debug, Serialize)]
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
    Agent {
        agent_id: AgentId,
    },
}

/// Classify recoverable native limitations without implying turn failure.
#[derive(Clone, Debug)]
pub enum ProviderWarningKind {
    /// Preserve a message whose native phase cannot be mapped to a known display role.
    UnsupportedMessageClassification,
    /// Optional compaction summary or metrics are missing while its known state remains visible.
    IncompleteCompactionMetadata,
    /// Report a classified native notice that does not itself establish turn failure.
    NativeNotice { category: ProviderErrorKind },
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
#[derive(Clone, Debug)]
pub struct ProviderWarning {
    pub severity: ProviderNoticeSeverity,
    pub scope: WarningScope,
    pub kind: ProviderWarningKind,
    pub message: SanitizedMessage,
}

/// Fence an unusable connection without manufacturing a completed turn.
#[derive(Clone, Debug)]
pub struct ProviderUnavailable {
    pub failure: ProviderOperationError,
    pub message: SanitizedMessage,
    /// Preserve the native cause for the live owner.
    pub cause: Option<Box<crate::ProviderError>>,
}

/// The most text that merged output deltas can carry in one event.
const OUTPUT_BYTES: usize = 64 * 1024;

/// Report whether later output for the same item can still join this event.
pub(crate) fn can_extend(event: &ProviderEvent) -> bool {
    output_text(event).is_some_and(|text| text.len() < OUTPUT_BYTES)
}

pub(crate) fn output_text(event: &ProviderEvent) -> Option<&str> {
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

impl ProviderEvent {
    /// Append `following` to this output delta when both extend the same item.
    ///
    /// Returns `false` and leaves both events unchanged when they are not adjacent output for one
    /// thread, turn, and item, or when the merged text would pass the 64 KiB merge boundary.
    pub fn coalesce_output(&mut self, following: &ProviderEvent) -> bool {
        if output_bytes(self).saturating_add(output_bytes(following)) > OUTPUT_BYTES {
            return false;
        }
        match (self, following) {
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

    /// Get a native timestamp when this observation carries one.
    pub fn event_time_ms(&self, fallback: i64) -> i64 {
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
            } => *usage.reported_at_ms(),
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
