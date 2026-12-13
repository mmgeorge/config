//! Correlate editor callbacks with an outstanding LSP request.
pub use crate::tools::lsp::Reply;
use forge_protocol::RpcRequest;
use serde::{Deserialize, Serialize};
use std::collections::BTreeMap;

/// Authorize the exact paths before the editor reads them.
#[derive(Clone, Serialize, Deserialize)]
pub struct Authorize {
    pub id: String,
    pub paths: Vec<String>,
}

impl RpcRequest for Authorize {
    const METHOD: &'static str = "session.active.lsp.authorize";
    type Response = BTreeMap<String, bool>;
}

/// Analyze either a complete buffer or a byte range in an ordered upload.
#[derive(Serialize, Deserialize)]
pub struct Analyze {
    pub id: String,
    pub path: String,
    pub source: String,
    #[serde(
        default,
        deserialize_with = "byte_count",
        skip_serializing_if = "Option::is_none"
    )]
    pub source_offset: Option<usize>,
    #[serde(
        default,
        deserialize_with = "byte_count",
        skip_serializing_if = "Option::is_none"
    )]
    pub source_total: Option<usize>,
}

impl RpcRequest for Analyze {
    const METHOD: &'static str = "session.active.lsp.analyze";
    type Response = Analysis;
}

/// Distinguish an incomplete transfer from an empty document.
#[derive(Serialize, Deserialize)]
#[serde(untagged)]
pub enum Analysis {
    Pending {
        pending: bool,
    },
    Complete {
        declarations: Vec<Declaration>,
        complete: bool,
    },
}

/// Publish editor coordinates and labels without the parser's internal state.
#[derive(Serialize, Deserialize)]
pub struct Declaration {
    pub name: String,
    pub kind: String,
    pub signature: String,
    pub visibility: String,
    pub line: usize,
    pub column: usize,
    pub start_line: usize,
    pub end_line: usize,
    pub parent: Option<usize>,
    pub depth: usize,
    pub range_start_line: usize,
    pub range_start_column: usize,
    pub range_end_line: usize,
    pub range_end_column: usize,
}

/// Deliver a query result, a mutation result or a native failure.
#[derive(Clone, Serialize, Deserialize)]
pub struct Respond<T = serde_json::Value> {
    pub id: String,
    #[serde(default)]
    pub result: T,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub failure: Option<String>,
}

impl<T: Serialize> RpcRequest for Respond<T> {
    const METHOD: &'static str = "session.active.lsp.respond";
    type Response = Accepted;
}

/// Confirm the live request accepted the reply.
#[derive(Serialize, Deserialize)]
pub struct Accepted {
    pub accepted: bool,
}

/// Reject explicit null coordinates while allowing a complete buffer to omit them.
fn byte_count<'de, D: serde::Deserializer<'de>>(input: D) -> Result<Option<usize>, D::Error> {
    usize::deserialize(input).map(Some)
}
