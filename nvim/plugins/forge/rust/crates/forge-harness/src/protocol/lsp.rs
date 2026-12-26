//! Correlate editor callbacks with an outstanding LSP request.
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

/// Analyze one complete buffer.
#[derive(Serialize, Deserialize)]
pub struct Analyze {
    pub id: String,
    pub path: String,
    pub source: String,
}

impl RpcRequest for Analyze {
    const METHOD: &'static str = "session.active.lsp.analyze";
    type Response = Analysis;
}

/// List the declarations of an analyzed buffer.
#[derive(Serialize, Deserialize)]
pub struct Analysis {
    pub declarations: Vec<Declaration>,
}

/// Publish editor coordinates and labels without the parser's internal state.
#[derive(Serialize, Deserialize)]
pub struct Declaration {
    pub name: String,
    pub(crate) kind: String,
    pub(crate) signature: String,
    pub(crate) visibility: String,
    pub(crate) line: usize,
    pub(crate) column: usize,
    pub(crate) start_line: usize,
    pub(crate) end_line: usize,
    pub(crate) parent: Option<usize>,
    pub(crate) depth: usize,
    pub(crate) range_start_line: usize,
    pub(crate) range_start_column: usize,
    pub(crate) range_end_line: usize,
    pub(crate) range_end_column: usize,
}

#[derive(Clone, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct SourceLine {
    pub line: u32,
    pub(crate) text: String,
    #[serde(default)]
    pub(crate) hit: bool,
}

#[derive(Clone, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub(crate) struct Row {
    pub(crate) path: String,
    pub(crate) line: u32,
    pub(crate) column: u32,
    pub(crate) text: String,
    pub(crate) modified: Option<bool>,
    #[serde(default)]
    pub(crate) indent: usize,
    #[serde(default)]
    pub(crate) excerpt: Vec<SourceLine>,
    pub(crate) excerpt_path: Option<String>,
    pub(crate) offset: Option<u32>,
    pub(crate) section: Option<String>,
}

/// Classify the selected server's diagnostic or symbol coverage.
#[derive(Clone, Deserialize, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub(crate) enum CoverageState {
    /// The native workspace request completed.
    Complete,
    /// Existing reports do not establish complete workspace coverage.
    Partial,
    /// The selected acquisition failed.
    Failed,
    /// The server cannot supply the requested acquisition.
    Unsupported,
}

impl CoverageState {
    /// Get the coverage label for tool output.
    pub(crate) fn label(&self) -> &'static str {
        match self {
            Self::Complete => "complete",
            Self::Partial => "partial",
            Self::Failed => "failed",
            Self::Unsupported => "unsupported",
        }
    }
}

#[derive(Clone, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub(crate) struct Coverage {
    pub(crate) name: String,
    pub(crate) root: String,
    pub(crate) state: CoverageState,
    pub(crate) message: Option<String>,
}

/// Carry the editor result and coverage for an authorized LSP query.
#[derive(Clone, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct Reply {
    pub(crate) rows: Vec<Row>,
    #[serde(rename = "source")]
    _source: String,
    pub(crate) next_offset: Option<u32>,
    pub(crate) next_line: Option<u32>,
    pub(crate) warnings: Option<Vec<String>>,
    pub(crate) hover: Option<String>,
    pub(crate) freshness: Option<String>,
    pub(crate) message: Option<String>,
    #[serde(default)]
    pub(crate) coverage: Vec<Coverage>,
    #[serde(default)]
    pub(crate) omitted_visibility: Vec<Row>,
    #[serde(default)]
    pub(crate) omitted_visibility_count: usize,
}

/// Deliver a query result, a mutation result or a native failure.
#[derive(Clone, Serialize, Deserialize)]
pub struct Respond<T> {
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
