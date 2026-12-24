use std::sync::Arc;

use serde::{Deserialize, Serialize};

/// Identify a child run without exposing the provider's native identifier format.
#[derive(Clone, Debug, Deserialize, Eq, Hash, PartialEq, Serialize)]
#[serde(try_from = "String", into = "String")]
pub struct AgentId(String);

impl AgentId {
    /// Create an opaque nonempty child identity.
    pub fn new(value: impl Into<String>) -> Result<Self, AgentIdError> {
        let value = value.into();
        if value.trim().is_empty() {
            return Err(AgentIdError);
        }
        Ok(Self(value))
    }

    /// Get the opaque child identity for equality or routing.
    pub fn as_str(&self) -> &str {
        &self.0
    }
}

impl TryFrom<String> for AgentId {
    type Error = AgentIdError;

    /// Validate deserialized agent identities using the constructor invariant.
    fn try_from(value: String) -> Result<Self, Self::Error> {
        Self::new(value)
    }
}

impl From<AgentId> for String {
    /// Encode the opaque identity for transport or persistence.
    fn from(value: AgentId) -> Self {
        value.0
    }
}

impl TryFrom<&str> for AgentId {
    type Error = AgentIdError;
    /// Validate a borrowed child identity at admission.
    fn try_from(value: &str) -> Result<Self, Self::Error> {
        Self::new(value)
    }
}

impl std::str::FromStr for AgentId {
    type Err = AgentIdError;
    /// Parse an opaque identity through the same checked admission constructor.
    fn from_str(value: &str) -> Result<Self, Self::Err> {
        Self::new(value)
    }
}

impl std::fmt::Display for AgentId {
    /// Render an opaque child identity at a presentation boundary.
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        self.0.fmt(formatter)
    }
}
/// Reject an empty child identity.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct AgentIdError;

impl std::fmt::Display for AgentIdError {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter.write_str("agent identity is empty")
    }
}

impl std::error::Error for AgentIdError {}

/// Preserve valid active and terminal child lifecycle payloads.
#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum AgentLifecycleEvent {
    /// Register a new child with its initial active state.
    Started {
        agent: Arc<AgentDescription>,
        state: AgentActiveState,
    },
    /// Refine metadata or active state for a registered child.
    Updated {
        agent: Arc<AgentDescription>,
        state: AgentActiveState,
    },
    /// Preserve a terminal child outcome without inventing cleanup evidence.
    Finished {
        agent: Arc<AgentDescription>,
        outcome: AgentOutcome,
    },
}
#[derive(Clone, Debug, Default, Deserialize, Serialize, Eq, PartialEq)]
/// Report whether a binding emits native child observations.
pub struct AgentCapability {
    pub observe: bool,
}

/// Identify the existing parent turn that initiated a child delegation.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct AgentDelegation {
    /// Identify the parent thread.
    pub parent_thread_id: crate::ThreadId,
    /// Identify the original delegating turn.
    pub parent_turn_id: crate::TurnId,
    /// Identify an observed delegating item when available.
    pub parent_item_id: Option<crate::ItemId>,
}

/// Describe child metadata independently of the enclosing event's child identity.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct AgentDescription {
    /// Model observed at child dispatch, independent of requested role defaults.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub model: Option<String>,
    /// Thinking level reported for this child execution.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub reasoning_effort: Option<String>,
    /// Preserve an observed parent agent relationship.
    pub parent_agent_id: Option<AgentId>,
    /// Attribute delegation only to its original known parent turn.
    pub delegation: Option<AgentDelegation>,
    /// Identify the child's own normalized thread when known.
    pub thread_id: Option<crate::ThreadId>,
    /// Profile name or its resolution state.
    #[serde(default)]
    pub definition: AgentProfile,
    /// Preserve the user-visible child label when available.
    pub nickname: Option<String>,
    /// Preserve the observed task summary when available.
    pub task: Option<String>,
}

/// Report whether the provider has resolved the child's profile.
#[derive(Clone, Debug, Default, Eq, PartialEq)]
pub enum AgentProfile {
    /// Provider metadata is still expected.
    Pending,
    /// Provider-reported profile name.
    Known(String),
    /// No profile name is available.
    #[default]
    Unavailable,
}

impl AgentProfile {
    /// Get the resolved profile name when available.
    pub fn as_deref(&self) -> Option<&str> {
        match self {
            Self::Known(name) => Some(name),
            Self::Pending | Self::Unavailable => None,
        }
    }

    /// Check whether the provider is still resolving the profile.
    pub fn is_pending(&self) -> bool {
        matches!(self, Self::Pending)
    }
}

impl From<Option<String>> for AgentProfile {
    fn from(name: Option<String>) -> Self {
        name.map_or(Self::Unavailable, Self::Known)
    }
}

impl Serialize for AgentProfile {
    fn serialize<S: serde::Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        let wire = match self {
            Self::Pending => AgentProfileWire::Pending(ProfileResolution::Pending),
            Self::Known(name) => AgentProfileWire::Known(name.as_str()),
            Self::Unavailable => AgentProfileWire::Unavailable,
        };
        wire.serialize(serializer)
    }
}

impl<'de> Deserialize<'de> for AgentProfile {
    fn deserialize<D: serde::Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
        Ok(match AgentProfileWire::deserialize(deserializer)? {
            AgentProfileWire::Pending(_) => Self::Pending,
            AgentProfileWire::Known(name) => Self::Known(name),
            AgentProfileWire::Unavailable => Self::Unavailable,
        })
    }
}

#[derive(Deserialize, Serialize)]
#[serde(untagged)]
enum AgentProfileWire<Name> {
    Known(Name),
    Pending(ProfileResolution),
    Unavailable,
}

#[derive(Deserialize, Serialize)]
#[serde(tag = "state", rename_all = "snake_case", deny_unknown_fields)]
enum ProfileResolution {
    Pending,
}

/// Describe a follow-up on the turn that sent it, independently of child lifecycle.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct AgentInteraction {
    pub thread_id: crate::ThreadId,
    pub turn_id: crate::TurnId,
    pub sender_label: Option<String>,
    pub target_label: Option<String>,
    pub summary: crate::SanitizedMessage,
    pub detail: Option<String>,
}

/// Associate an agent with its own thread and native lifecycle.
#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum AgentEvent {
    Interaction(AgentInteraction),
    /// Associate this agent with its own normalized thread.
    #[serde(rename = "conversation_resolved")]
    ThreadResolved { thread_id: crate::ThreadId },
    /// Preserve a typed active or terminal lifecycle observation.
    Lifecycle { event: AgentLifecycleEvent },
}

/// Report an active child with live work or a resumable wait.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum AgentActiveState {
    /// Initialize the child before native work begins.
    Starting,
    /// Perform native child work.
    Running,
    /// Wait for input or another dependency without finishing.
    Waiting,
}

/// Report an observed child end without implying resource collection.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum AgentOutcome {
    /// Execution ended without a reliable result.
    Unknown,
    /// Preserve normal native completion.
    Completed,
    /// Preserve the classified native failure.
    Failed(crate::ProviderOperationError),
    /// Preserve a stop without normal completion.
    Interrupted,
    /// Preserve explicit child closure.
    Closed,
}
