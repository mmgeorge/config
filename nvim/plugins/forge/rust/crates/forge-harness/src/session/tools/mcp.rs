mod stdio;

pub use stdio::run_stdio;

use super::ControlToolDefinition;
use serde::{Deserialize, Serialize};

/// HTTP matches string and numeric IDs exactly and rejects malformed identities.
#[derive(Default, Deserialize, Serialize)]
#[serde(untagged)]
pub(crate) enum RequestId {
    Text(String),
    Unsigned(u64),
    Signed(i64),
    Fractional(f64),
    #[default]
    Null,
    #[serde(skip_serializing)]
    Malformed(serde::de::IgnoredAny),
}

impl RequestId {
    pub(crate) fn valid(&self) -> bool {
        matches!(
            self,
            Self::Text(_) | Self::Unsigned(_) | Self::Signed(_) | Self::Fractional(_)
        )
    }
}

/// Serialize exactly one JSON-RPC result or error while retaining the caller's ID.
#[derive(Serialize)]
pub(crate) struct Response<T, Id = RequestId> {
    jsonrpc: &'static str,
    id: Id,
    #[serde(flatten)]
    outcome: Outcome<T>,
}

impl<T, Id> Response<T, Id> {
    /// Create a successful response without converting its payload into JSON first.
    pub(crate) fn success(id: Id, result: T) -> Self {
        Self {
            jsonrpc: "2.0",
            id,
            outcome: Outcome::Result(result),
        }
    }

    /// Create a protocol failure with the existing MCP error code and message.
    pub(crate) fn failure(id: Id, code: i32, message: String) -> Self {
        Self {
            jsonrpc: "2.0",
            id,
            outcome: Outcome::Error(ProtocolError { code, message }),
        }
    }
}

#[derive(Serialize)]
#[serde(rename_all = "lowercase")]
enum Outcome<T> {
    Result(T),
    Error(ProtocolError),
}

#[derive(Serialize)]
struct ProtocolError {
    code: i32,
    message: String,
}

/// Advertise the existing MCP protocol and server identity.
#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
pub(crate) struct Initialization {
    protocol_version: &'static str,
    capabilities: Capabilities,
    server_info: ServerInfo,
}

impl Initialization {
    /// Create the transport's existing initialization payload.
    pub(crate) fn new(version: &'static str) -> Self {
        Self {
            protocol_version: "2025-03-26",
            capabilities: Capabilities { tools: Empty {} },
            server_info: ServerInfo {
                name: "forge-harness-control",
                version,
            },
        }
    }
}

#[derive(Serialize)]
struct Capabilities {
    tools: Empty,
}

#[derive(Serialize)]
struct ServerInfo {
    name: &'static str,
    version: &'static str,
}

/// Encode an empty MCP result as an object rather than null.
#[derive(Serialize)]
pub(crate) struct Empty {}

/// Borrow the canonical definitions until the transport serializes the response.
#[derive(Serialize)]
pub(crate) struct Tools<'a> {
    pub(crate) tools: &'a [ControlToolDefinition],
}

/// Preserve MCP's required text content and optional structured payload.
#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
pub(crate) struct CallResult<T = ()> {
    content: [Content; 1],
    #[serde(skip_serializing_if = "Option::is_none")]
    structured_content: Option<T>,
    #[serde(skip_serializing_if = "Option::is_none")]
    is_error: Option<bool>,
}

impl<T: Serialize> CallResult<T> {
    /// Encode a structured result once as the text content required by MCP clients.
    pub(crate) fn structured(payload: T) -> crate::error::Result<Self> {
        let text = crate::codec::to_string(&payload)?;
        Ok(Self {
            content: [Content::Text { text }],
            structured_content: Some(payload),
            is_error: None,
        })
    }
}

impl CallResult {
    /// Create the existing text-only success shape.
    pub(crate) fn text(text: String) -> Self {
        Self {
            content: [Content::Text { text }],
            structured_content: None,
            is_error: None,
        }
    }

    /// Mark a tool failure without turning it into a JSON-RPC protocol error.
    pub(crate) fn failure(text: String) -> Self {
        Self {
            content: [Content::Text { text }],
            structured_content: None,
            is_error: Some(true),
        }
    }
}

#[derive(Serialize)]
#[serde(tag = "type", rename_all = "lowercase")]
enum Content {
    Text { text: String },
}
