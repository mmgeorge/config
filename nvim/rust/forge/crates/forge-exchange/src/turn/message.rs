use forge_provider_api::{
    AgentMessageRole, ItemCompletion, ItemEvent, ItemId, ItemStart, MessageClassification,
    MessageItemEvent, MessageOutcome, ProviderError, ProviderFailureKind, ProviderOperation,
    ReasoningKind, SubmissionId,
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
    pub fn is_assistant_prose(self) -> bool {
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
pub enum MessageContent {
    User {
        submission_id: Option<SubmissionId>,
    },
    Agent {
        classification: MessageClassification,
        /// The parent still owed a synthesis of delegated results when this prose arrived.
        #[serde(default, skip_serializing_if = "std::ops::Not::not")]
        awaiting_child: bool,
    },
    Reasoning {
        kind: ReasoningKind,
    },
}

/// Retain the admitted text so replay cannot replace an item's initial evidence.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct MessageStart {
    pub content: MessageContent,
    pub text: String,
}

/// Facts read from one saved message row and its addressed body range.
pub struct SavedMessage {
    /// Original local rendering identity.
    pub id: String,
    /// Original provider item identity.
    pub provider_id: ItemId,
    /// Retained native content kind and classification.
    pub content: MessageContent,
    /// Checks that were outstanding at the message observation.
    pub pending_check_results: Vec<String>,
    /// Last committed message lifecycle state.
    pub state: MessageState,
    /// Text from the retained UTF-8 stream.
    pub text: String,
    /// Original accepted display time.
    pub opened_at_ms: i64,
    /// Last committed nonempty append sequence.
    pub append_sequence: u64,
}

/// Own one native message or reasoning item under its original turn.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct Message {
    pub id: String,
    pub provider_id: ItemId,
    pub content: MessageContent,
    pub start: MessageStart,
    /// Tool runs awaiting a complete result at message start or native response classification.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub pending_check_results: Vec<String>,
    pub state: MessageState,
    pub text: String,
    #[serde(skip)]
    opened_at_ms: i64,
    #[serde(skip)]
    pub has_visible_text: bool,
    /// Sequence of nonempty native appends to this item.
    #[serde(default, skip_serializing)]
    pub append_sequence: u64,
}

impl PartialEq for Message {
    /// Compare published fields independently of resident state.
    fn eq(&self, other: &Self) -> bool {
        let Self {
            id,
            provider_id,
            content,
            start,
            pending_check_results,
            state,
            text,
            opened_at_ms: _,
            has_visible_text: _,
            append_sequence: _,
        } = self;
        *id == other.id
            && *provider_id == other.provider_id
            && *content == other.content
            && *start == other.start
            && *pending_check_results == other.pending_check_results
            && *state == other.state
            && *text == other.text
    }
}

/// Keep the previous frontier of a staged message append.
#[derive(Debug)]
pub struct MessageAppendUndo {
    bytes: usize,
    sequence: u64,
    visible: bool,
}

/// Retain the facts a classification or authoritative completion can replace.
#[derive(Debug)]
pub struct MessageLifecycleUndo {
    content: MessageContent,
    checks: Option<Vec<String>>,
    state: MessageState,
    append: MessageAppendUndo,
    text: Option<String>,
}

impl Message {
    /// Capture the prior extent without copying the existing message text.
    pub fn stage_append(&self) -> MessageAppendUndo {
        MessageAppendUndo {
            bytes: self.text.len(),
            sequence: self.append_sequence,
            visible: self.has_visible_text,
        }
    }

    /// Restore the pre-append extent and report whether layout also changed.
    pub fn restore_append(&mut self, previous: MessageAppendUndo) -> bool {
        let layout_changed = self.has_visible_text != previous.visible;
        self.text.truncate(previous.bytes);
        self.append_sequence = previous.sequence;
        self.has_visible_text = previous.visible;
        layout_changed
    }

    /// Capture only the prior text or checks that the accepted transition can replace.
    pub fn stage_lifecycle(
        &self,
        event: &ItemEvent,
        incoming_checks: bool,
    ) -> Option<MessageLifecycleUndo> {
        let (checks, text) = match event {
            ItemEvent::Message {
                event: MessageItemEvent::Classified(MessageClassification::Known(_)),
            } if self.classification() == MessageClassification::Unclassified => (
                incoming_checks.then(|| self.pending_check_results.clone()),
                None,
            ),
            ItemEvent::Completed(
                ItemCompletion::AgentMessage(completed)
                | ItemCompletion::Reasoning(completed)
                | ItemCompletion::UserMessage(completed),
            ) if self.state == MessageState::Streaming => (
                None,
                (self.text != completed.text.as_str()).then(|| self.text.clone()),
            ),
            _ => return None,
        };
        Some(MessageLifecycleUndo {
            content: self.content.clone(),
            checks,
            state: self.state,
            append: self.stage_append(),
            text,
        })
    }

    pub fn restore_lifecycle(&mut self, previous: MessageLifecycleUndo) {
        self.content = previous.content;
        if let Some(checks) = previous.checks {
            self.pending_check_results = checks;
        }
        self.state = previous.state;
        if let Some(text) = previous.text {
            self.text = text;
        }
        self.restore_append(previous.append);
    }

    /// Create an admitted message using its ordinal among the turn's messages.
    pub fn from_provider_start(
        turn_id: &str,
        message_ordinal: usize,
        item_id: &ItemId,
        started: &ItemStart,
        pending_check_results: Vec<String>,
        observed_at_ms: i64,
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
            opened_at_ms: observed_at_ms,
            has_visible_text: !text.trim().is_empty(),
            append_sequence: 0,
        })
    }

    /// Reconstruct the visible facts of a saved message for explicit history reads.
    pub fn from_saved(saved: SavedMessage) -> Self {
        let SavedMessage {
            id,
            provider_id,
            content,
            pending_check_results,
            state,
            text,
            opened_at_ms,
            append_sequence,
        } = saved;
        Self {
            id,
            provider_id,
            start: MessageStart {
                content: content.clone(),
                text: String::new(),
            },
            content,
            pending_check_results,
            state,
            has_visible_text: !text.trim().is_empty(),
            text,
            opened_at_ms,
            append_sequence,
        }
    }

    /// Validate replay against admitted evidence, which later classifications and text do not change.
    pub fn replay_provider_start(&self, started: &ItemStart) -> Result<(), ProviderError> {
        let (content, text) = Self::provider_start_evidence(started)?;
        if self.start.content != content || self.start.text != text {
            return Err(Self::provider_protocol_error());
        }
        Ok(())
    }

    /// Classify or complete a message once its owning turn accepts the event.
    /// A streaming completion replaces the old text. A terminal replay checks the retained text.
    pub fn record_provider_lifecycle(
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
                    ..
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
                    self.replace_text(&completed.text);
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
    pub fn provider_protocol_error() -> ProviderError {
        ProviderError::failure(ProviderOperation::TurnStart, ProviderFailureKind::Protocol)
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
                    awaiting_child: false,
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
                ..
            } => MessageKind::Unknown,
            MessageContent::Agent {
                classification: MessageClassification::Known(_),
                ..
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
    /// Keep native response evidence while presenting an interim answer as commentary.
    pub fn awaits_child(&self) -> bool {
        matches!(
            self.content,
            MessageContent::Agent {
                awaiting_child: true,
                ..
            }
        )
    }

    /// Get the optional prose role without guessing a reasoning or user role.
    pub fn role(&self) -> Option<AgentMessageRole> {
        match &self.content {
            MessageContent::Agent {
                classification: MessageClassification::Known(role),
                ..
            } => Some(if self.awaits_child() {
                AgentMessageRole::Commentary
            } else {
                *role
            }),
            MessageContent::Agent {
                classification: MessageClassification::Unclassified,
                ..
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
            MessageContent::Agent { classification, .. } => classification,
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
                ..
            } => MessageDelivery::Unknown,
            MessageContent::Agent {
                classification: MessageClassification::Known(AgentMessageRole::Commentary),
                ..
            } => MessageDelivery::Commentary,
            MessageContent::Agent {
                classification: MessageClassification::Known(AgentMessageRole::Response),
                awaiting_child,
            } => {
                if *awaiting_child {
                    MessageDelivery::Commentary
                } else {
                    MessageDelivery::Final
                }
            }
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

    /// Get the original accepted timestamp used for saved message placement.
    pub fn opened_at_ms(&self) -> i64 {
        self.opened_at_ms
    }

    pub(super) fn push_text(&mut self, text: &str) {
        self.text.push_str(text);
    }

    pub(super) fn replace_text(&mut self, text: &str) {
        self.text.clear();
        self.text.push_str(text);
    }
}

/// Preserve first-seen native item positions within one host turn.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum TurnItem {
    Message { id: String },
    Tool { id: String },
}
