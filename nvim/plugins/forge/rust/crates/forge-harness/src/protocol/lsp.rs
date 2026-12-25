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

#[derive(Clone, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub(crate) struct SourceLine {
    pub line: u32,
    pub text: String,
    #[serde(default)]
    pub hit: bool,
}

#[derive(Clone, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub(crate) struct Row {
    pub path: String,
    pub line: u32,
    pub column: u32,
    pub text: String,
    pub modified: Option<bool>,
    #[serde(default)]
    pub indent: usize,
    #[serde(default)]
    pub excerpt: Vec<SourceLine>,
    pub excerpt_path: Option<String>,
    pub offset: Option<u32>,
    pub section: Option<String>,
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
    pub name: String,
    pub root: String,
    pub state: CoverageState,
    pub message: Option<String>,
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

impl Reply {
    /// Report one unmodified line from an open editor buffer.
    pub fn buffer_line(path: String, line: u32, column: u32, text: impl Into<String>) -> Self {
        Self {
            rows: vec![Row {
                path,
                line,
                column,
                text: text.into(),
                modified: Some(false),
                indent: 0,
                excerpt: Vec::new(),
                excerpt_path: None,
                offset: None,
                section: None,
            }],
            _source: "buffer".into(),
            next_offset: None,
            next_line: None,
            warnings: None,
            hover: None,
            freshness: None,
            message: None,
            coverage: Vec::new(),
            omitted_visibility: Vec::new(),
            omitted_visibility_count: 0,
        }
    }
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

/// Reject explicit null coordinates while allowing a complete buffer to omit them.
fn byte_count<'de, D: serde::Deserializer<'de>>(input: D) -> Result<Option<usize>, D::Error> {
    usize::deserialize(input).map(Some)
}
