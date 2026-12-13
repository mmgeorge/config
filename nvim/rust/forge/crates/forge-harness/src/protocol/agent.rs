//! Child controls accepted by the root session owner.
use crate::agent::{Agent, AgentMessage, AgentPromptSelection, AgentTask, SpawnAgentRequest};
use crate::attachment::AttachmentSelection;
use crate::exchange::agent_command::AgentInterruption;
use forge_protocol::RpcRequest;
use serde::{Deserialize, Serialize};

/// Admit a new child with an optional model selection and source files.
#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct StartAgent {
    /// Identify retries of this assignment.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub operation_id: Option<String>,
    /// Share profile, access and prompt validation with provider-initiated spawns.
    #[serde(flatten)]
    pub assignment: SpawnAgentRequest,
    /// Select model settings for this child only.
    #[serde(
        default,
        skip_serializing_if = "Option::is_none",
        deserialize_with = "selection"
    )]
    pub selection: Option<AgentPromptSelection>,
    /// Resolve paths against the parent workspace.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub attachments: Vec<AttachmentSelection>,
    // The owner validates command metadata separately. Keep it out of the strict spawn body.
    #[serde(default, skip_serializing)]
    _command: serde::de::IgnoredAny,
}

impl StartAgent {
    /// Start an assignment without overriding the profile's model settings.
    pub fn new(operation_id: impl Into<String>, assignment: SpawnAgentRequest) -> Self {
        Self {
            operation_id: Some(operation_id.into()),
            assignment,
            selection: None,
            attachments: Vec::new(),
            _command: serde::de::IgnoredAny,
        }
    }
}

impl RpcRequest for StartAgent {
    const METHOD: &'static str = "session.active.agent.start";
    type Response = Admission;
}

/// Send an informational note without creating another assignment.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct SendMessage {
    /// Identify retries of this note.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub operation_id: Option<String>,
    /// Address a child by identity or task path.
    pub target: String,
    /// Deliver this text to the child's inbox.
    pub message: String,
    /// Resolve paths against the parent workspace.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub attachments: Vec<AttachmentSelection>,
}

impl SendMessage {
    /// Address a text-only message to an existing child.
    pub fn new(
        operation_id: impl Into<String>,
        target: impl Into<String>,
        message: impl Into<String>,
    ) -> Self {
        Self {
            operation_id: Some(operation_id.into()),
            target: target.into(),
            message: message.into(),
            attachments: Vec::new(),
        }
    }
}

impl RpcRequest for SendMessage {
    const METHOD: &'static str = "session.active.agent.message.send";
    type Response = AgentMessage;
}

/// Queue another assignment on an existing child conversation.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct FollowUp {
    /// Identify the recipient and the new instructions.
    #[serde(flatten)]
    pub prompt: SendMessage,
    /// Override the model settings for this assignment.
    #[serde(
        default,
        skip_serializing_if = "Option::is_none",
        deserialize_with = "selection"
    )]
    pub selection: Option<AgentPromptSelection>,
}

impl FollowUp {
    /// Continue with the child's existing model settings.
    pub fn new(
        operation_id: impl Into<String>,
        target: impl Into<String>,
        message: impl Into<String>,
    ) -> Self {
        Self {
            prompt: SendMessage::new(operation_id, target, message),
            selection: None,
        }
    }
}

impl RpcRequest for FollowUp {
    const METHOD: &'static str = "session.active.agent.followup";
    type Response = Admission;
}

/// Capture one child, optionally restricting cancellation to the task seen by the editor.
#[derive(Debug, Deserialize, Serialize)]
pub struct Interrupt {
    /// Identify retries of this interruption.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub operation_id: Option<String>,
    /// Address a child by identity or task path.
    pub target: String,
    /// Reject the interruption if the child moved to another assignment.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub task_id: Option<String>,
}

impl Interrupt {
    /// Interrupt the addressed child's current assignment.
    pub fn new(operation_id: impl Into<String>, target: impl Into<String>) -> Self {
        Self {
            operation_id: Some(operation_id.into()),
            target: target.into(),
            task_id: None,
        }
    }
}

impl RpcRequest for Interrupt {
    const METHOD: &'static str = "session.active.agent.interrupt";
    type Response = Interrupted;
}

/// Interrupt every child in the addressed session.
#[derive(Debug, Deserialize, Serialize)]
pub struct InterruptAll {
    /// Identify retries of this interruption.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub operation_id: Option<String>,
}

impl RpcRequest for InterruptAll {
    const METHOD: &'static str = "session.active.agent.interrupt_all";
    type Response = Interrupted;
}

/// Pair the reusable child identity with this particular assignment.
#[derive(Debug, Deserialize, Serialize)]
pub struct Admission<A = Agent, T = AgentTask> {
    /// Identify the child conversation.
    pub agent: A,
    /// Identify the newly admitted or replayed assignment.
    pub task: T,
}

/// Report the collection result for each selected child.
#[derive(Debug, Deserialize, Serialize)]
pub struct Interrupted {
    /// Indicate that the owner processed the interruption.
    pub interrupted: bool,
    /// Retain failures alongside successful child interruptions.
    pub(crate) targets: Vec<AgentInterruption>,
}

/// Reject explicit null selections while accepting omitted model controls.
fn selection<'de, D: serde::Deserializer<'de>>(
    deserializer: D,
) -> Result<Option<AgentPromptSelection>, D::Error> {
    AgentPromptSelection::deserialize(deserializer).map(Some)
}
