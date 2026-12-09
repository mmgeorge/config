use forge_provider_api::{
    AgentMessageRole, ItemCompletion, ItemEvent, ItemId, ItemStart, MessageClassification,
    MessageItemEvent, MessageOutcome, ProviderError, ProviderFailure, ProviderFailureKind,
    ProviderOperation, ReasoningKind, SubmissionId,
};
use serde::{Deserialize, Serialize};

/// Describe the presentation role without conflating prose with reasoning.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum MessageKind {
    User,
    Unknown,
    Assistant,
    Reasoning,
    ReasoningSummary,
}

impl MessageKind {
    /// Check whether this message can supply assistant prose to the transcript.
    ///
    /// Unclassified assistant prose can stream before the provider reports its role.
    pub(crate) fn is_assistant_prose(self) -> bool {
        match self {
            Self::Assistant | Self::Unknown => true,
            Self::User | Self::Reasoning | Self::ReasoningSummary => false,
        }
    }
}

/// Preserve positive prose classification separately from content completion.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum MessageDelivery {
    Unknown,
    Commentary,
    Final,
}

/// Preserve the native content boundary independently of its owning turn.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum MessageState {
    Streaming,
    Completed,
    Interrupted,
}

/// Keep each message item's immutable native content family explicit.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(tag = "content", rename_all = "snake_case")]
pub(crate) enum MessageContent {
    User {
        submission_id: Option<SubmissionId>,
    },
    Agent {
        classification: MessageClassification,
    },
    Reasoning {
        kind: ReasoningKind,
    },
}

/// Retain the admitted text so replay cannot replace an item's initial evidence.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub(crate) struct MessageStart {
    pub content: MessageContent,
    pub text: String,
}

/// Own one native message or reasoning item under its original turn.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct Message {
    pub(crate) id: String,
    pub(crate) provider_id: ItemId,
    pub(crate) content: MessageContent,
    pub(crate) start: MessageStart,
    /// Tool runs awaiting a complete result at message start or native response classification.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub(crate) pending_check_results: Vec<String>,
    pub(crate) state: MessageState,
    pub(crate) text: String,
    #[serde(skip)]
    pub(crate) has_visible_text: bool,
    /// Sequence of nonempty native appends to this item.
    #[serde(default, skip_serializing)]
    pub(crate) append_sequence: u64,
}

impl Message {
    /// Create an admitted message using its ordinal among the turn's messages.
    pub(crate) fn from_provider_start(
        turn_id: &str,
        message_ordinal: usize,
        item_id: &ItemId,
        started: &ItemStart,
        pending_check_results: Vec<String>,
    ) -> Result<Self, ProviderError> {
        if message_ordinal == 0 {
            return Err(Self::provider_protocol_error());
        }
        let (content, text) = Self::provider_start_evidence(started)?;
        Ok(Self {
            id: format!("{turn_id}:message:{message_ordinal}"),
            provider_id: item_id.clone(),
            start: MessageStart {
                content: content.clone(),
                text: text.to_owned(),
            },
            content,
            pending_check_results,
            state: MessageState::Streaming,
            text: text.to_owned(),
            has_visible_text: !text.trim().is_empty(),
            append_sequence: 0,
        })
    }

    /// Validate replay against admitted evidence, which later classifications and text do not change.
    pub(crate) fn replay_provider_start(&self, started: &ItemStart) -> Result<(), ProviderError> {
        let (content, text) = Self::provider_start_evidence(started)?;
        if self.start.content != content || self.start.text != text {
            return Err(Self::provider_protocol_error());
        }
        Ok(())
    }

    /// Classify or complete a message once its owning turn accepts the event.
    /// A streaming completion replaces the old text. A terminal replay checks the retained text.
    pub(crate) fn record_provider_lifecycle(
        &mut self,
        event: &ItemEvent,
        pending_check_results: Vec<String>,
    ) -> Result<bool, ProviderError> {
        let protocol = Self::provider_protocol_error;
        match event {
            ItemEvent::Message {
                event: MessageItemEvent::Classified(classification),
            } => {
                let MessageContent::Agent {
                    classification: current,
                } = &mut self.content
                else {
                    return Err(protocol());
                };
                match (*current, classification) {
                    (_, MessageClassification::Unclassified) => return Ok(false),
                    (MessageClassification::Unclassified, MessageClassification::Known(role)) => {
                        *current = MessageClassification::Known(*role);
                        if !pending_check_results.is_empty() {
                            self.pending_check_results.extend(pending_check_results);
                            self.pending_check_results.sort_unstable();
                            self.pending_check_results.dedup();
                        }
                    }
                    (
                        MessageClassification::Known(previous),
                        MessageClassification::Known(incoming),
                    ) if previous == *incoming => return Ok(false),
                    (MessageClassification::Known(_), MessageClassification::Known(_)) => {
                        return Err(protocol());
                    }
                }
            }
            ItemEvent::Completed(completion) => {
                let completed = match (&self.content, completion) {
                    (MessageContent::User { .. }, ItemCompletion::UserMessage(value))
                    | (MessageContent::Agent { .. }, ItemCompletion::AgentMessage(value))
                    | (MessageContent::Reasoning { .. }, ItemCompletion::Reasoning(value)) => value,
                    (
                        MessageContent::User { .. }
                        | MessageContent::Agent { .. }
                        | MessageContent::Reasoning { .. },
                        ItemCompletion::UserMessage(_)
                        | ItemCompletion::AgentMessage(_)
                        | ItemCompletion::Reasoning(_)
                        | ItemCompletion::CommandExecution(_)
                        | ItemCompletion::FileChange(_)
                        | ItemCompletion::ToolCall(_),
                    ) => return Err(protocol()),
                };
                let state = match completed.outcome {
                    MessageOutcome::Completed => MessageState::Completed,
                    MessageOutcome::Interrupted => MessageState::Interrupted,
                };
                let text_changed = self.text != completed.text.as_str();
                if self.state != MessageState::Streaming {
                    return if self.state == state && !text_changed {
                        Ok(false)
                    } else {
                        Err(protocol())
                    };
                }
                self.state = state;
                if text_changed {
                    self.text.clone_from(&completed.text);
                }
                self.has_visible_text = !completed.text.trim().is_empty();
            }
            ItemEvent::Started(_)
            | ItemEvent::Tool { .. }
            | ItemEvent::Message {
                event: MessageItemEvent::Delta(_),
            } => return Err(protocol()),
        }
        Ok(true)
    }

    /// Reject provider evidence that changes a message's admitted identity or lifecycle.
    pub(crate) fn provider_protocol_error() -> ProviderError {
        ProviderError::Failure(ProviderFailure::new(
            ProviderOperation::TurnStart,
            ProviderFailureKind::Protocol,
        ))
    }

    fn provider_start_evidence(start: &ItemStart) -> Result<(MessageContent, &str), ProviderError> {
        match start {
            ItemStart::UserMessage(start) => Ok((
                MessageContent::User {
                    submission_id: start.submission_id.clone(),
                },
                &start.text,
            )),
            ItemStart::AgentMessage(start) => Ok((
                MessageContent::Agent {
                    classification: start.classification,
                },
                &start.text,
            )),
            ItemStart::Reasoning(start) => {
                Ok((MessageContent::Reasoning { kind: start.kind }, &start.text))
            }
            ItemStart::CommandExecution(_) | ItemStart::FileChange(_) | ItemStart::ToolCall(_) => {
                Err(Self::provider_protocol_error())
            }
        }
    }

    /// Borrow durable message metadata while storage writes text as a separate stream.
    pub(crate) fn metadata(&self) -> impl Serialize + '_ {
        #[derive(Serialize)]
        struct Metadata<'message> {
            id: &'message str,
            provider_id: &'message ItemId,
            content: &'message MessageContent,
            start: &'message MessageStart,
            pending_check_results: &'message [String],
            state: MessageState,
        }

        Metadata {
            id: &self.id,
            provider_id: &self.provider_id,
            content: &self.content,
            start: &self.start,
            pending_check_results: &self.pending_check_results,
            state: self.state,
        }
    }

    /// Get the stable local rendering identity.
    pub fn id(&self) -> &str {
        &self.id
    }
    /// Get the positively established content family.
    pub fn kind(&self) -> MessageKind {
        match &self.content {
            MessageContent::User { .. } => MessageKind::User,
            MessageContent::Agent {
                classification: MessageClassification::Unclassified,
            } => MessageKind::Unknown,
            MessageContent::Agent {
                classification: MessageClassification::Known(_),
            } => MessageKind::Assistant,
            MessageContent::Reasoning {
                kind: ReasoningKind::Full,
            } => MessageKind::Reasoning,
            MessageContent::Reasoning {
                kind: ReasoningKind::Summary,
            } => MessageKind::ReasoningSummary,
        }
    }
    /// Get the original native item's host-normalized identity.
    pub fn provider_id(&self) -> &ItemId {
        &self.provider_id
    }
    /// Get the native input association without copying attachment contents.
    pub fn submission_id(&self) -> Option<&SubmissionId> {
        match &self.content {
            MessageContent::User { submission_id } => submission_id.as_ref(),
            MessageContent::Agent { .. } | MessageContent::Reasoning { .. } => None,
        }
    }
    /// Get the optional prose role without guessing a reasoning or user role.
    pub fn role(&self) -> Option<AgentMessageRole> {
        match &self.content {
            MessageContent::Agent {
                classification: MessageClassification::Known(role),
            } => Some(*role),
            MessageContent::Agent {
                classification: MessageClassification::Unclassified,
            }
            | MessageContent::User { .. }
            | MessageContent::Reasoning { .. } => None,
        }
    }
    /// Get the native reasoning representation when this is a reasoning item.
    pub fn reasoning_kind(&self) -> Option<ReasoningKind> {
        match self.content {
            MessageContent::Reasoning { kind } => Some(kind),
            MessageContent::User { .. } | MessageContent::Agent { .. } => None,
        }
    }
    /// Get prose classification while retaining absence for non-prose content.
    pub fn classification(&self) -> MessageClassification {
        match self.content {
            MessageContent::Agent { classification } => classification,
            MessageContent::User { .. } | MessageContent::Reasoning { .. } => {
                MessageClassification::Unclassified
            }
        }
    }
    /// Get the rendering phase independently of item completion.
    pub fn delivery(&self) -> MessageDelivery {
        match &self.content {
            MessageContent::User { .. } => MessageDelivery::Final,
            MessageContent::Reasoning { .. } => MessageDelivery::Commentary,
            MessageContent::Agent {
                classification: MessageClassification::Unclassified,
            } => MessageDelivery::Unknown,
            MessageContent::Agent {
                classification: MessageClassification::Known(AgentMessageRole::Commentary),
            } => MessageDelivery::Commentary,
            MessageContent::Agent {
                classification: MessageClassification::Known(AgentMessageRole::Response),
            } => MessageDelivery::Final,
        }
    }
    /// Get the immutable content lifecycle state.
    pub fn state(&self) -> MessageState {
        self.state
    }
    /// Get retained text without granting mutation of terminal history.
    pub fn text(&self) -> &str {
        &self.text
    }
}

/// Preserve first-seen native item positions within one host turn.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum TurnItem {
    Message { id: String },
    Tool { id: String },
}
