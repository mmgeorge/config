//! In-process MCP server that serves Harness control tools over `mcp_message`.
//!
//! The CLI treats `forge-harness-control` as an SDK server: it sends MCP JSON-RPC messages as
//! control requests and expects each JSON-RPC response wrapped in `{"mcp_response": ...}`. The
//! tool list is the current invocation's list, so a call to a tool the invocation did not
//! authorize is answered with a tool error rather than reaching Harness.

use forge_provider_api::control::ControlToolDefinition;
use serde::{Deserialize, Serialize};
use serde_json::Value;

/// One decoded MCP message sent to the host tool server.
pub(crate) enum HostToolMessage {
    Immediate(Value),
    Call {
        id: Value,
        name: String,
        arguments: Value,
        tool_use_id: Option<String>,
    },
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Request {
    #[serde(deserialize_with = "present_id")]
    id: Option<Value>,
    #[serde(deserialize_with = "super::wire::optional_field")]
    method: Option<String>,
    #[serde(deserialize_with = "super::wire::optional_field")]
    params: Option<Call>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Call {
    #[serde(deserialize_with = "super::wire::optional_field")]
    name: Option<String>,
    #[serde(default = "super::wire::empty_object")]
    arguments: Value,
    #[serde(rename = "_meta", deserialize_with = "super::wire::optional_field")]
    metadata: Option<Metadata>,
}

#[derive(Deserialize)]
struct Metadata {
    #[serde(rename = "claudecode/toolUseId")]
    tool_use_id: Option<String>,
}

#[derive(Serialize)]
struct Envelope<'a> {
    mcp_response: Response<'a>,
}

#[derive(Serialize)]
struct Response<'a> {
    jsonrpc: &'static str,
    id: Value,
    #[serde(flatten)]
    outcome: Outcome<'a>,
}

#[derive(Serialize)]
#[serde(rename_all = "snake_case")]
enum Outcome<'a> {
    Result(Reply<'a>),
    Error { code: i32, message: &'static str },
}

#[derive(Serialize)]
#[serde(untagged, rename_all_fields = "camelCase")]
enum Reply<'a> {
    Initialize {
        protocol_version: &'static str,
        capabilities: Capabilities,
        server_info: ServerInfo,
    },
    List {
        tools: &'a [ControlToolDefinition],
    },
    Call {
        content: [Text; 1],
        is_error: bool,
    },
    Acknowledge {},
}

#[derive(Serialize)]
struct Capabilities {
    tools: ToolCapabilities,
}

#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
struct ToolCapabilities {
    list_changed: bool,
}

#[derive(Serialize)]
struct ServerInfo {
    name: &'static str,
    version: &'static str,
}

#[derive(Serialize)]
struct Text {
    #[serde(rename = "type")]
    kind: &'static str,
    text: String,
}

/// Preserve an explicit null id, which is distinct from a notification.
fn present_id<'de, D: serde::Deserializer<'de>>(
    deserializer: D,
) -> Result<Option<Value>, D::Error> {
    Value::deserialize(deserializer).map(Some)
}

fn response(id: Value, outcome: Outcome<'_>) -> Value {
    serde_json::to_value(Envelope {
        mcp_response: Response {
            jsonrpc: "2.0",
            id,
            outcome,
        },
    })
    .expect("MCP responses contain only JSON-compatible fields")
}

/// Decode one MCP message against the tools the current invocation authorizes.
pub(crate) fn handle(message: Value, tools: &[ControlToolDefinition]) -> HostToolMessage {
    let Request { id, method, params } = serde_json::from_value(message).unwrap_or_default();
    let notification = id.is_none();
    let id = id.unwrap_or_else(|| 0.into());
    let reply = match method.as_deref() {
        Some("initialize") => Reply::Initialize {
            protocol_version: "2025-06-18",
            capabilities: Capabilities {
                tools: ToolCapabilities { list_changed: true },
            },
            server_info: ServerInfo {
                name: super::tool_targets::HOST_TOOL_SERVER,
                version: env!("CARGO_PKG_VERSION"),
            },
        },
        Some("tools/list") => Reply::List { tools },
        Some("tools/call") => {
            let Call {
                name,
                arguments,
                metadata,
            } = params.unwrap_or_else(|| Call {
                name: None,
                arguments: super::wire::empty_object(),
                metadata: None,
            });
            return HostToolMessage::Call {
                id,
                name: name.unwrap_or_default(),
                arguments,
                tool_use_id: metadata.and_then(|metadata| metadata.tool_use_id),
            };
        }
        Some("ping") => Reply::Acknowledge {},
        _ if notification => Reply::Acknowledge {},
        _ => {
            return HostToolMessage::Immediate(response(
                id,
                Outcome::Error {
                    code: -32601,
                    message: "Method not found",
                },
            ));
        }
    };
    HostToolMessage::Immediate(response(id, Outcome::Result(reply)))
}

/// Encode a completed tool call.
pub(crate) fn call_result(id: Value, outcome: Result<String, String>) -> Value {
    let (text, is_error) = match outcome {
        Ok(text) => (text, false),
        Err(text) => (text, true),
    };
    response(
        id,
        Outcome::Result(Reply::Call {
            content: [Text { kind: "text", text }],
            is_error,
        }),
    )
}

/// Build the notification that makes the CLI list the tools again.
pub(crate) fn list_changed() -> Value {
    #[derive(Serialize)]
    struct Notification {
        jsonrpc: &'static str,
        method: &'static str,
    }
    serde_json::to_value(Notification {
        jsonrpc: "2.0",
        method: "notifications/tools/list_changed",
    })
    .expect("static MCP notification serializes")
}
