//! Control requests and responses exchanged in both directions over stream-json.
//!
//! Each side chooses the `request_id` of the requests it sends and answers every request it
//! receives exactly once with the same id. A request this adapter does not implement is answered
//! with an error response, as the CLI expects.

use serde::{Deserialize, Serialize};
use serde_json::{Map, Value};

/// A request the CLI sends to the client.
#[derive(Clone, Debug, PartialEq)]
pub(crate) struct InboundControlRequest {
    pub request_id: String,
    pub request: InboundControl,
}

/// The inbound request kinds this adapter answers; any other subtype receives an error.
#[derive(Clone, Debug, PartialEq)]
pub(crate) enum InboundControl {
    CanUseTool(Box<CanUseTool>),
    HookCallback { callback_id: String, input: Value },
    McpMessage { server_name: String, message: Value },
    Other { subtype: String },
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
    #[serde(flatten)]
    pub extra: Map<String, Value>,
}

/// The MCP server that owns a requested MCP tool.
#[derive(Clone, Debug, Deserialize, PartialEq)]
pub(crate) struct McpServerOrigin {
    pub name: String,
}

impl InboundControlRequest {
    pub(crate) fn from_value(mut value: Value) -> Result<Self, serde_json::Error> {
        use serde::de::Error;
        let request_id = take_text(&mut value, "request_id")
            .ok_or_else(|| serde_json::Error::custom("control request has no id"))?;
        let mut request = value
            .get_mut("request")
            .map(Value::take)
            .ok_or_else(|| serde_json::Error::custom("control request has no body"))?;
        let request = match request.get("subtype").and_then(Value::as_str) {
            Some("can_use_tool") => {
                InboundControl::CanUseTool(Box::new(serde_json::from_value(request)?))
            }
            Some("hook_callback") => InboundControl::HookCallback {
                callback_id: take_text(&mut request, "callback_id").unwrap_or_default(),
                input: request
                    .get_mut("input")
                    .map(Value::take)
                    .unwrap_or_default(),
            },
            Some("mcp_message") => InboundControl::McpMessage {
                server_name: take_text(&mut request, "server_name")
                    .ok_or_else(|| serde_json::Error::custom("mcp_message has no server"))?,
                message: request
                    .get_mut("message")
                    .map(Value::take)
                    .unwrap_or_default(),
            },
            _ => InboundControl::Other {
                subtype: take_text(&mut request, "subtype").unwrap_or_default(),
            },
        };
        Ok(Self {
            request_id,
            request,
        })
    }
}

/// A response to a control request, in either direction.
#[derive(Clone, Debug, PartialEq)]
pub(crate) struct ControlResponse {
    pub request_id: String,
    pub outcome: Result<Value, ControlError>,
}

/// An error a control request ended with.
#[derive(Clone, Debug, PartialEq)]
pub(crate) struct ControlError {
    pub message: String,
    pub code: Option<String>,
}

impl ControlResponse {
    pub(crate) fn from_value(mut value: Value) -> Result<Self, serde_json::Error> {
        use serde::de::Error;
        let response = value
            .get_mut("response")
            .ok_or_else(|| serde_json::Error::custom("control response has no body"))?;
        let request_id = take_text(response, "request_id")
            .ok_or_else(|| serde_json::Error::custom("control response has no id"))?;
        let outcome = match response.get("subtype").and_then(Value::as_str) {
            Some("success") => Ok(response
                .get_mut("response")
                .map(Value::take)
                .unwrap_or_else(|| Value::Object(Map::new()))),
            Some("error") => Err(ControlError {
                message: take_text(response, "error").unwrap_or_default(),
                code: take_text(response, "error_code"),
            }),
            _ => return Err(serde_json::Error::custom("control response has no outcome")),
        };
        Ok(Self {
            request_id,
            outcome,
        })
    }
}

fn take_text(value: &mut Value, field: &str) -> Option<String> {
    match value.get_mut(field)?.take() {
        Value::String(text) => Some(text),
        _ => None,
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
    RewindConversation {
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
        settings: Value,
    },
    McpMessage {
        server_name: String,
        message: Value,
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
            Self::RewindConversation { .. } => "rewind_conversation",
            Self::SetPermissionMode { .. } => "set_permission_mode",
            Self::SetModel { .. } => "set_model",
            Self::RenameSession { .. } => "rename_session",
            Self::ApplyFlagSettings { .. } => "apply_flag_settings",
            Self::McpMessage { .. } => "mcp_message",
            Self::McpStatus {} => "mcp_status",
            Self::GetContextUsage {} => "get_context_usage",
        }
    }
}

/// Decode only displayable fields from the native status response, never server configuration.
#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
pub(crate) struct McpStatusResponse {
    pub mcp_servers: Vec<McpServerObservation>,
}

#[derive(Deserialize)]
pub(crate) struct McpServerObservation {
    pub name: String,
    pub status: McpConnectionStatus,
    pub error: Option<Value>,
    pub tools: Option<Vec<forge_provider_api::catalog::McpToolDefinition>>,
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
    #[serde(default, deserialize_with = "super::optional_message")]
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

/// The first request of every session, which configures the CLI for this client.
#[derive(Clone, Debug, Default, PartialEq, Serialize)]
#[serde(rename_all = "camelCase")]
pub(crate) struct Initialize {
    /// Hook callbacks registered by id; this adapter registers none.
    pub hooks: Option<Value>,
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
    #[serde(skip_serializing_if = "Map::is_empty")]
    pub tool_aliases: Map<String, Value>,
}

/// Initialize response fields this adapter reads.
#[derive(Clone, Debug, Default, Deserialize, PartialEq)]
pub(crate) struct InitializeResponse {
    /// Subscription metadata for this process's account.
    #[serde(default, deserialize_with = "optional_account")]
    pub account: Option<AccountUsageInfo>,
    #[serde(default)]
    pub models: Vec<ModelInfo>,
    #[serde(default)]
    pub commands: Vec<Value>,
    #[serde(default)]
    pub pid: Option<u64>,
    #[serde(default)]
    pub capabilities: Vec<String>,
    #[serde(default)]
    pub claude_code_version: Option<String>,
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

/// Decode optional account metadata without failing the initialize handshake.
fn optional_account<'de, D: serde::Deserializer<'de>>(
    deserializer: D,
) -> Result<Option<AccountUsageInfo>, D::Error> {
    Ok(serde_json::from_value(Value::deserialize(deserializer)?).ok())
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

/// Move the client's answer into a control frame ready for serialization.
pub(crate) fn response_frame(
    request_id: &str,
    outcome: Result<Value, String>,
) -> impl Serialize + '_ {
    #[derive(Serialize)]
    #[serde(tag = "subtype", rename_all = "snake_case")]
    enum Response<'a> {
        Success {
            request_id: &'a str,
            response: Value,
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
#[derive(Clone, Debug, PartialEq)]
pub(crate) enum PermissionDecision {
    Allow {
        updated_input: Value,
        tool_use_id: String,
    },
    Deny {
        message: String,
        interrupt: bool,
        tool_use_id: String,
    },
}

impl From<PermissionDecision> for Value {
    /// Encode the CLI's permission decision while moving the original tool input.
    fn from(decision: PermissionDecision) -> Self {
        match decision {
            PermissionDecision::Allow {
                updated_input,
                tool_use_id,
            } => Self::Object(Map::from_iter([
                ("behavior".into(), "allow".into()),
                ("updatedInput".into(), updated_input),
                ("toolUseID".into(), tool_use_id.into()),
            ])),
            PermissionDecision::Deny {
                message,
                interrupt,
                tool_use_id,
            } => {
                let mut fields = Map::from_iter([
                    ("behavior".into(), "deny".into()),
                    ("message".into(), message.into()),
                    ("toolUseID".into(), tool_use_id.into()),
                ]);
                if interrupt {
                    fields.insert("interrupt".into(), Self::Bool(true));
                }
                Self::Object(fields)
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    #[test]
    fn outbound_requests_use_the_cli_field_names() {
        let request = OutboundControl::Initialize(Initialize {
            append_system_prompt: Some("rules".into()),
            system_prompt_snapshot: Some(false),
            ..Default::default()
        });
        assert_eq!(
            serde_json::to_value(request_frame("req-1", &request)).unwrap(),
            json!({"type":"control_request","request_id":"req-1","request":{
                "subtype":"initialize","hooks":null,"appendSystemPrompt":"rules",
                "systemPromptSnapshot":false}})
        );
        assert_eq!(
            serde_json::to_value(OutboundControl::Interrupt {
                cancel_queued: Some(true)
            })
            .unwrap(),
            json!({"subtype":"interrupt","cancel_queued":true})
        );
        assert_eq!(
            Value::from(PermissionDecision::Allow {
                updated_input: json!({"a":1}),
                tool_use_id: "toolu".into()
            }),
            json!({"behavior":"allow","updatedInput":{"a":1},"toolUseID":"toolu"})
        );
    }

    #[test]
    fn responses_decode_success_and_error_outcomes() {
        let success = ControlResponse::from_value(json!({"type":"control_response","response":{
            "subtype":"success","request_id":"one","response":{"still_queued":[]}}}))
        .unwrap();
        assert_eq!(success.outcome, Ok(json!({"still_queued":[]})));
        let failure = ControlResponse::from_value(json!({"type":"control_response","response":{
            "subtype":"error","request_id":"two","error":"nope","error_code":"not_found"}}))
        .unwrap();
        assert_eq!(
            failure.outcome.unwrap_err().code.as_deref(),
            Some("not_found")
        );

        let encoded = serde_json::to_value(response_frame("three", Ok(Value::Null))).unwrap();
        assert_eq!(
            encoded,
            json!({
                "type": "control_response",
                "response": {"subtype":"success", "request_id":"three", "response":null}
            })
        );
        assert_eq!(
            ControlResponse::from_value(encoded).unwrap().outcome,
            Ok(Value::Null)
        );
        let omitted = ControlResponse::from_value(json!({
            "response": {"subtype":"success", "request_id":"four"}
        }))
        .unwrap();
        assert_eq!(omitted.outcome, Ok(json!({})));
    }
}
