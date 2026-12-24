//! Control requests and responses exchanged in both directions over stream-json.
//!
//! Each side chooses the `request_id` of the requests it sends and answers every request it
//! receives exactly once with the same id. A request this adapter does not implement is answered
//! with an error response, as the CLI expects.

use serde::{Deserialize, Serialize};
use serde_json::Value;

/// A request the CLI sends to the client.
#[derive(Clone, Debug, PartialEq)]
pub(crate) struct InboundControlRequest {
    pub request_id: String,
    pub request: InboundControl,
}

/// The inbound request kinds this adapter answers; any other subtype receives an error.
#[derive(Clone, Debug, Deserialize, PartialEq)]
#[serde(tag = "subtype", rename_all = "snake_case")]
pub(crate) enum InboundControl {
    CanUseTool(Box<CanUseTool>),
    HookCallback {
        #[serde(default, deserialize_with = "super::optional_field")]
        callback_id: Option<String>,
        #[serde(default, deserialize_with = "super::optional_field")]
        input: Option<HookEvent>,
    },
    McpMessage {
        server_name: String,
        #[serde(default, deserialize_with = "super::optional_field")]
        message: Option<crate::tools::Request>,
    },
    #[serde(skip)]
    Other {
        subtype: String,
    },
}

/// A permission request for one tool invocation.
#[derive(Clone, Debug, Deserialize, PartialEq)]
pub(crate) struct CanUseTool {
    pub tool_name: String,
    #[serde(default)]
    pub input: Value,
    pub tool_use_id: String,
    #[serde(default)]
    pub title: Option<String>,
    #[serde(default)]
    pub display_name: Option<String>,
    #[serde(default)]
    pub description: Option<String>,
    #[serde(default)]
    pub blocked_path: Option<String>,
    #[serde(default)]
    pub decision_reason: Option<String>,
    #[serde(default)]
    pub mcp_server: Option<McpServerOrigin>,
    #[serde(default)]
    pub requires_user_interaction: Option<bool>,
    #[serde(default)]
    pub agent_id: Option<String>,
}

/// The MCP server that owns a requested MCP tool.
#[derive(Clone, Debug, Deserialize, PartialEq)]
pub(crate) struct McpServerOrigin {
    pub name: String,
}

impl InboundControlRequest {
    pub(crate) fn decode(line: &str) -> Result<Self, serde_json::Error> {
        #[derive(Deserialize)]
        struct Frame<T> {
            request_id: String,
            request: T,
        }
        let Frame {
            request_id,
            request,
        } = serde_json::from_str::<Frame<super::OptionalField<super::Subtype>>>(line)?;
        let subtype = request.known().unwrap_or_default().subtype;
        let request = match subtype.as_str() {
            "can_use_tool" | "hook_callback" | "mcp_message" => {
                serde_json::from_str::<Frame<InboundControl>>(line)?.request
            }
            _ => InboundControl::Other { subtype },
        };
        Ok(Self {
            request_id,
            request,
        })
    }
}

/// Identify the waiting caller before decoding its operation-specific response body.
#[derive(Clone, Debug, PartialEq)]
pub(crate) struct ControlResponse {
    pub request_id: String,
    pub outcome: Result<(), ControlError>,
}

/// An error a control request ended with.
#[derive(Clone, Debug, PartialEq)]
pub(crate) struct ControlError {
    pub message: String,
    pub code: Option<String>,
}

impl ControlResponse {
    /// A missing success body means an empty object. Let the operation interpret explicit null.
    pub(crate) fn body<T: serde::de::DeserializeOwned>(line: &str) -> serde_json::Result<T> {
        #[derive(Deserialize)]
        struct Frame<T> {
            response: Success<T>,
        }
        #[derive(Deserialize)]
        #[serde(bound(deserialize = "T: Deserialize<'de>"))]
        struct Success<T> {
            #[serde(default, deserialize_with = "present")]
            response: Option<T>,
        }
        fn present<'de, D: serde::Deserializer<'de>, T: Deserialize<'de>>(
            deserializer: D,
        ) -> Result<Option<T>, D::Error> {
            T::deserialize(deserializer).map(Some)
        }

        let frame: Frame<T> = serde_json::from_str(line)?;
        match frame.response.response {
            Some(body) => Ok(body),
            None => T::deserialize(serde::de::value::MapDeserializer::new(std::iter::empty::<(
                String,
                String,
            )>())),
        }
    }

    pub(crate) fn decode(line: &str) -> Result<Self, serde_json::Error> {
        #[derive(Deserialize)]
        struct Frame {
            response: Response,
        }
        #[derive(Deserialize)]
        #[serde(tag = "subtype", rename_all = "snake_case")]
        enum Response {
            Success {
                request_id: String,
            },
            Error {
                request_id: String,
                #[serde(default, deserialize_with = "super::optional_field")]
                error: Option<String>,
                #[serde(default, deserialize_with = "super::optional_field")]
                error_code: Option<String>,
            },
        }
        let Frame { response } = serde_json::from_str(line)?;
        Ok(match response {
            Response::Success { request_id } => Self {
                request_id,
                outcome: Ok(()),
            },
            Response::Error {
                request_id,
                error,
                error_code,
            } => Self {
                request_id,
                outcome: Err(ControlError {
                    message: error.unwrap_or_default(),
                    code: error_code,
                }),
            },
        })
    }
}

/// A request the client sends to the CLI.
#[derive(Clone, Debug, PartialEq, Serialize)]
#[serde(tag = "subtype", rename_all = "snake_case")]
pub(crate) enum OutboundControl {
    Initialize(Initialize),
    Interrupt {
        #[serde(skip_serializing_if = "Option::is_none")]
        cancel_queued: Option<bool>,
    },
    /// Remove the target user message and the suffix that follows it.
    #[serde(rename = "rewind_conversation")]
    RewindThread {
        target_message_uuid: String,
        last_seen_user_message_uuid: String,
    },
    SetPermissionMode {
        mode: String,
    },
    SetModel {
        model: Option<String>,
    },
    RenameSession {
        title: String,
        source: &'static str,
    },
    ApplyFlagSettings {
        settings: FlagSettings,
    },
    McpMessage {
        server_name: String,
        message: crate::tools::ListChanged,
    },
    McpSetServers {
        servers: std::collections::BTreeMap<String, crate::process::McpServer>,
    },
    McpStatus {},
    GetContextUsage {},
}

impl OutboundControl {
    /// Name the request kind for diagnostics without exposing its fields.
    pub(crate) fn subtype(&self) -> &'static str {
        match self {
            Self::Initialize(_) => "initialize",
            Self::Interrupt { .. } => "interrupt",
            Self::RewindThread { .. } => "rewind_conversation",
            Self::SetPermissionMode { .. } => "set_permission_mode",
            Self::SetModel { .. } => "set_model",
            Self::RenameSession { .. } => "rename_session",
            Self::ApplyFlagSettings { .. } => "apply_flag_settings",
            Self::McpMessage { .. } => "mcp_message",
            Self::McpSetServers { .. } => "mcp_set_servers",
            Self::McpStatus {} => "mcp_status",
            Self::GetContextUsage {} => "get_context_usage",
        }
    }
}

/// Confirm which server definitions the CLI added and removed.
#[derive(Deserialize)]
pub(crate) struct McpSetServersResponse {
    pub added: Vec<String>,
    pub removed: Vec<String>,
}

/// Decode only displayable fields, ignoring credentials and launch parameters.
#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
pub(crate) struct McpStatusResponse {
    pub mcp_servers: Vec<McpServerObservation>,
}

#[derive(Deserialize)]
pub(crate) struct McpServerObservation {
    pub name: String,
    #[serde(default, deserialize_with = "super::optional_field")]
    pub config: Option<ReportedTransport>,
    pub status: McpConnectionStatus,
    pub error: Option<forge_provider_runtime::error::McpError>,
    pub tools: Option<Vec<forge_provider_api::catalog::McpToolDefinition>>,
}

#[derive(Deserialize)]
pub(crate) struct ReportedTransport {
    #[serde(rename = "type")]
    pub kind: Option<String>,
}

#[derive(Deserialize)]
#[serde(rename_all = "kebab-case")]
pub(crate) enum McpConnectionStatus {
    Connected,
    Failed,
    NeedsAuth,
    Pending,
    Disabled,
    #[serde(other)]
    Unknown,
}

/// Decode the CLI's application-level result inside a successful control response.
#[derive(Debug, Deserialize)]
#[serde(rename_all = "camelCase")]
pub(crate) struct RewindResponse {
    pub rewound: bool,
    pub target_message_uuid: Option<String>,
    pub reason: Option<RewindRefusal>,
    #[serde(default, deserialize_with = "super::optional_field")]
    pub error: Option<String>,
}

/// Distinguish a missing target from refusals that protect the live history.
#[derive(Debug, Deserialize)]
#[serde(rename_all = "snake_case")]
pub(crate) enum RewindRefusal {
    TargetNotFound,
    PersistFailed,
    StateChanged,
    #[serde(other)]
    Other,
}

/// Update the next turn's reasoning effort, clearing any previous override on null.
#[derive(Clone, Debug, PartialEq, Serialize)]
#[serde(rename_all = "camelCase")]
pub(crate) struct FlagSettings {
    pub effort_level: Option<String>,
}

/// Register the callbacks Claude should send to this host.
#[derive(Clone, Debug, PartialEq, Serialize)]
#[serde(rename_all = "PascalCase")]
pub(crate) struct Hooks {
    pub instructions_loaded: [Hook; 1],
    #[serde(skip_serializing_if = "Option::is_none")]
    pub pre_tool_use: Option<[AgentHook; 1]>,
}

/// Restrict the host admission hook to explicit agent launches.
#[derive(Clone, Debug, PartialEq, Serialize)]
#[serde(rename_all = "camelCase")]
pub(crate) struct AgentHook {
    pub matcher: &'static str,
    pub hook_callback_ids: [&'static str; 1],
}

/// Associate one native hook event with its host callback.
#[derive(Clone, Debug, PartialEq, Serialize)]
#[serde(rename_all = "camelCase")]
pub(crate) struct Hook {
    pub hook_callback_ids: [&'static str; 1],
}

/// The first request of every session, which configures the CLI for this client.
#[derive(Clone, Debug, Default, PartialEq, Serialize)]
#[serde(rename_all = "camelCase")]
pub(crate) struct Initialize {
    /// Hook callbacks registered for non-isolated sessions.
    pub hooks: Option<Hooks>,
    /// Names of in-process MCP servers the client serves over `mcp_message`.
    #[serde(skip_serializing_if = "Vec::is_empty")]
    pub sdk_mcp_servers: Vec<String>,
    /// Replace the CLI prompt for isolated text generation.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub system_prompt: Option<String>,
    /// System prompt text appended to the CLI's own prompt.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub append_system_prompt: Option<String>,
    /// `false` makes a resumed session use the current system prompt instead of the one it was
    /// created with, so updated host instructions apply after resume.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub system_prompt_snapshot: Option<bool>,
    /// Built-in tool names mapped to replacement tool names.
    #[serde(skip_serializing_if = "std::collections::BTreeMap::is_empty")]
    pub tool_aliases: std::collections::BTreeMap<String, String>,
}

/// Initialize response fields this adapter reads.
#[derive(Clone, Debug, Default, Deserialize, PartialEq)]
pub(crate) struct InitializeResponse {
    /// Subscription metadata for this process's account.
    #[serde(default, deserialize_with = "super::optional_field")]
    pub account: Option<AccountUsageInfo>,
    #[serde(default)]
    pub models: Vec<ModelInfo>,
    #[serde(default, deserialize_with = "super::reported_rows")]
    pub agents: Option<Vec<AgentInfo>>,
    #[serde(default)]
    pub commands: Vec<serde::de::IgnoredAny>,
    #[serde(default)]
    pub pid: Option<u64>,
    #[serde(default)]
    pub capabilities: Vec<String>,
    #[serde(default)]
    pub claude_code_version: Option<String>,
}

/// Initialization describes available agent types without certifying permission to invoke them.
#[derive(Clone, Debug, Deserialize, PartialEq)]
pub(crate) struct AgentInfo {
    pub name: String,
    pub description: Option<String>,
    pub model: Option<String>,
    #[serde(default, deserialize_with = "super::optional_field")]
    pub effort: Option<String>,
}

/// Account metadata needed to display tier or billing mode.
#[derive(Clone, Debug, Default, Deserialize, PartialEq)]
#[serde(rename_all = "camelCase")]
pub(crate) struct AccountUsageInfo {
    /// Provider-reported subscription label.
    pub subscription_type: Option<String>,
    /// Whether the CLI reports an API-key source.
    pub api_key_source: Option<String>,
}

/// One model the CLI can run.
#[derive(Clone, Debug, Deserialize, PartialEq)]
#[serde(rename_all = "camelCase")]
pub(crate) struct ModelInfo {
    pub value: String,
    #[serde(default)]
    pub resolved_model: Option<String>,
    #[serde(default)]
    pub display_name: Option<String>,
    #[serde(default)]
    pub description: Option<String>,
    #[serde(default)]
    pub supports_effort: Option<bool>,
    #[serde(default)]
    pub supported_effort_levels: Vec<String>,
    #[serde(default)]
    pub supports_adaptive_thinking: Option<bool>,
}

/// Borrow a control request through serialization to the wire.
pub(crate) fn request_frame<'a>(
    request_id: &'a str,
    request: &'a OutboundControl,
) -> impl Serialize + 'a {
    #[derive(Serialize)]
    struct RequestFrame<'a> {
        #[serde(rename = "type")]
        kind: &'static str,
        request_id: &'a str,
        request: &'a OutboundControl,
    }

    RequestFrame {
        kind: "control_request",
        request_id,
        request,
    }
}

/// Keep request-specific replies typed until the transport writes the shared envelope.
#[derive(Serialize)]
#[serde(untagged)]
pub(crate) enum ControlReply {
    Permission(PermissionDecision),
    Hook(HookReply),
    Mcp(crate::tools::Envelope),
}

/// Move the client's answer into a control frame ready for serialization.
pub(crate) fn response_frame(
    request_id: &str,
    outcome: Result<ControlReply, String>,
) -> impl Serialize + '_ {
    #[derive(Serialize)]
    #[serde(tag = "subtype", rename_all = "snake_case")]
    enum Response<'a> {
        Success {
            request_id: &'a str,
            response: ControlReply,
        },
        Error {
            request_id: &'a str,
            error: String,
        },
    }

    #[derive(Serialize)]
    struct ResponseFrame<'a> {
        #[serde(rename = "type")]
        kind: &'static str,
        response: Response<'a>,
    }

    ResponseFrame {
        kind: "control_response",
        response: match outcome {
            Ok(response) => Response::Success {
                request_id,
                response,
            },
            Err(error) => Response::Error { request_id, error },
        },
    }
}

/// The permission decision returned for `can_use_tool`.
#[derive(Clone, Debug, PartialEq, Serialize)]
#[serde(tag = "behavior", rename_all = "snake_case")]
pub(crate) enum PermissionDecision {
    Allow {
        #[serde(rename = "updatedInput")]
        updated_input: Value,
        #[serde(rename = "toolUseID")]
        tool_use_id: String,
    },
    Deny {
        message: String,
        #[serde(skip_serializing_if = "std::ops::Not::not")]
        interrupt: bool,
        #[serde(rename = "toolUseID")]
        tool_use_id: String,
    },
}

/// Decode the identity of a loaded instruction file.
#[derive(Clone, Debug, Deserialize, PartialEq)]
#[serde(tag = "hook_event_name")]
pub(crate) enum HookEvent {
    PreToolUse {
        tool_name: String,
        tool_use_id: String,
        agent_id: Option<String>,
        tool_input: AgentInput,
    },
    InstructionsLoaded {
        file_path: String,
        prompt_id: String,
    },
}

/// Reject launches outside the foreground thread's collection boundary.
#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
pub(crate) struct AgentInput {
    #[serde(default)]
    pub run_in_background: bool,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub team_name: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub subagent_type: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub model: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub effort: Option<String>,
    // updatedInput replaces the complete invocation, including provider extensions.
    #[serde(flatten)]
    other: std::collections::BTreeMap<String, Value>,
}

/// Keep processing the CLI hook after recording its observation.
#[derive(Serialize)]
pub(crate) struct HookReply {
    pub r#continue: bool,
    #[serde(rename = "hookSpecificOutput", skip_serializing_if = "Option::is_none")]
    pub output: Option<AgentHookOutput>,
}

/// Keep input edits independent of Claude's normal permission decision.
#[derive(Serialize)]
#[serde(untagged, rename_all_fields = "camelCase")]
pub(crate) enum AgentHookOutput {
    Deny {
        hook_event_name: &'static str,
        permission_decision: &'static str,
        permission_decision_reason: &'static str,
    },
    Update {
        hook_event_name: &'static str,
        updated_input: AgentInput,
    },
}

impl AgentHookOutput {
    /// Reject only the matching invocation without stopping the parent.
    pub(crate) fn deny(reason: &'static str) -> Self {
        Self::Deny {
            hook_event_name: "PreToolUse",
            permission_decision: "deny",
            permission_decision_reason: reason,
        }
    }

    /// Preserve the native definition, including hooks, tool denials and plugin settings.
    pub(crate) fn apply(
        mut input: AgentInput,
        preference: &forge_provider_api::AgentOverride,
    ) -> Option<Self> {
        if preference.enabled == Some(false) {
            return Some(Self::deny("This agent is disabled in Forge."));
        }
        // Agent accepts family selectors only. Never silently substitute a family for a version.
        if let Some(model) = preference.model.as_deref() {
            if !crate::AGENT_MODELS.contains(&model) {
                return Some(Self::deny("Claude Agent requires a model family. Reset the model in /agents edit."));
            }
            input.model = Some(model.to_owned());
        }
        if preference.model.is_none() && (input.effort.is_some() || preference.effort.is_none()) {
            return None;
        }
        if input.effort.is_none() {
            input.effort.clone_from(&preference.effort);
        }
        Some(Self::Update { hook_event_name: "PreToolUse", updated_input: input })
    }
}
