//! In-process MCP server that serves Harness control tools over `mcp_message`.
//!
//! The CLI treats `forge-harness-control` as an SDK server: it sends MCP JSON-RPC messages as
//! control requests and expects each JSON-RPC response wrapped in `{"mcp_response": ...}`. The
//! tool list is the current invocation's list, so a call to a tool the invocation did not
//! authorize is answered with a tool error rather than reaching Harness.

pub(crate) mod targets;

use forge_provider_api::control::ControlToolDefinition;
use serde::{Deserialize, Serialize};
use serde_json::Value;

/// Missing IDs identify notifications. An explicit null is echoed in the response.
#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
#[serde(untagged)]
pub(crate) enum RequestId {
    Text(String),
    Number(serde_json::Number),
    Null,
}

/// One decoded MCP message sent to the host tool server.
pub(crate) enum HostToolMessage {
    Immediate(Envelope),
    Call { id: RequestId, call: Call },
}

#[derive(Clone, Debug, Default, Deserialize, PartialEq)]
#[serde(default)]
pub(crate) struct Request {
    #[serde(deserialize_with = "present_id")]
    id: Option<RequestId>,
    #[serde(deserialize_with = "crate::transport::wire::optional_field")]
    method: Option<String>,
    #[serde(deserialize_with = "crate::transport::wire::optional_field")]
    params: Option<Call>,
}

#[derive(Clone, Debug, Default, Deserialize, PartialEq)]
#[serde(default)]
pub(crate) struct Call {
    #[serde(deserialize_with = "crate::transport::wire::optional_field")]
    name: Option<String>,
    #[serde(default = "crate::transport::wire::empty_object")]
    arguments: Value,
    #[serde(
        rename = "_meta",
        deserialize_with = "crate::transport::wire::optional_field"
    )]
    metadata: Option<Metadata>,
}

impl Call {
    pub(crate) fn name(&self) -> &str {
        self.name.as_deref().unwrap_or_default()
    }

    pub(crate) fn tool_use_id(&self) -> Option<&str> {
        self.metadata.as_ref()?.tool_use_id.as_deref()
    }

    /// Forward arguments unchanged to the tool selected by name.
    pub(crate) fn into_invocation(
        self,
        item_id: Option<forge_provider_api::ItemId>,
    ) -> Result<forge_provider_api::control::ToolCall, String> {
        let id = self
            .metadata
            .and_then(|metadata| metadata.tool_use_id)
            .unwrap_or_else(|| uuid::Uuid::new_v4().to_string());
        Ok(forge_provider_api::control::ToolCall {
            id: forge_provider_api::control::ToolCallId::new(id)
                .map_err(|error| error.to_string())?,
            item_id,
            name: self.name.unwrap_or_default(),
            arguments: self.arguments.into(),
        })
    }
}

#[derive(Clone, Debug, Deserialize, PartialEq)]
struct Metadata {
    #[serde(rename = "claudecode/toolUseId")]
    tool_use_id: Option<String>,
}

#[derive(Serialize)]
pub(crate) struct Envelope {
    mcp_response: Response,
}

#[derive(Serialize)]
struct Response {
    jsonrpc: &'static str,
    id: RequestId,
    #[serde(flatten)]
    outcome: Outcome,
}

#[derive(Serialize)]
#[serde(rename_all = "snake_case")]
enum Outcome {
    Result(Reply),
    Error { code: i32, message: &'static str },
}

#[derive(Serialize)]
#[serde(untagged, rename_all_fields = "camelCase")]
enum Reply {
    Initialize {
        protocol_version: &'static str,
        capabilities: Capabilities,
        server_info: ServerInfo,
    },
    List {
        tools: Vec<ControlToolDefinition>,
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
) -> Result<Option<RequestId>, D::Error> {
    RequestId::deserialize(deserializer).map(Some)
}

fn response(id: RequestId, outcome: Outcome) -> Envelope {
    Envelope {
        mcp_response: Response {
            jsonrpc: "2.0",
            id,
            outcome,
        },
    }
}

/// Decode one MCP message against the tools the current invocation authorizes.
pub(crate) fn handle(message: Request, tools: &[ControlToolDefinition]) -> HostToolMessage {
    let Request { id, method, params } = message;
    let notification = id.is_none();
    let id = id.unwrap_or_else(|| RequestId::Number(0.into()));
    let reply = match method.as_deref() {
        Some("initialize") => Reply::Initialize {
            protocol_version: "2025-06-18",
            capabilities: Capabilities {
                tools: ToolCapabilities { list_changed: true },
            },
            server_info: ServerInfo {
                name: crate::tools::targets::HOST_TOOL_SERVER,
                version: env!("CARGO_PKG_VERSION"),
            },
        },
        Some("tools/list") => Reply::List {
            tools: tools.to_vec(),
        },
        Some("tools/call") => {
            return HostToolMessage::Call {
                id,
                call: params.unwrap_or_else(|| Call {
                    name: None,
                    arguments: crate::transport::wire::empty_object(),
                    metadata: None,
                }),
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
pub(crate) fn call_result(id: RequestId, outcome: Result<String, String>) -> Envelope {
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

/// Notify the CLI that the current invocation exposes a different tool list.
#[derive(Clone, Debug, PartialEq, Serialize)]
pub(crate) struct ListChanged {
    jsonrpc: &'static str,
    method: &'static str,
}

pub(crate) fn list_changed() -> ListChanged {
    ListChanged {
        jsonrpc: "2.0",
        method: "notifications/tools/list_changed",
    }
}
