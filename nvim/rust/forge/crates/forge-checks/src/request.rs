//! Define configuration edits and cursor-bound requests independently of check execution.
use super::OutputStream;
use schemars::JsonSchema;
use serde::{Deserialize, Serialize};
use std::path::PathBuf;

/// List saved check definitions in one workspace.
#[derive(Deserialize, JsonSchema, Serialize)]
#[serde(deny_unknown_fields)]
pub struct DefinitionList {
    /// Absolute workspace root. Omit for the session workspace.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub workspace: Option<PathBuf>,
}

/// Inspect one saved check definition.
#[derive(Deserialize, JsonSchema, Serialize)]
#[serde(deny_unknown_fields)]
pub struct DefinitionDetails {
    /// Saved check name.
    pub check: String,
    /// Absolute workspace root. Omit for the session workspace.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub workspace: Option<PathBuf>,
}

/// Start one saved check without changing the session workspace.
#[derive(Deserialize, JsonSchema, Serialize)]
#[serde(deny_unknown_fields)]
pub struct RunToolRequest {
    /// Saved check name.
    pub check: String,
    /// Operation to invoke on the selected definition.
    pub operation: super::explicit::Operation,
    /// Coverage within the target workspace.
    pub select: super::explicit::Selector,
    /// Absolute workspace root. Omit for the session workspace.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub workspace: Option<PathBuf>,
}

#[derive(Clone, Debug, Default, Deserialize, JsonSchema, Serialize)]
#[serde(deny_unknown_fields)]
pub struct DetailCursor {
    pub command_index: usize,
    pub offset: u64,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub result: Option<ResultPageCursor>,
}

/// Bind structured pagination to the immutable command and collection it traverses.
#[derive(Clone, Debug, Deserialize, JsonSchema, Serialize)]
#[serde(deny_unknown_fields)]
pub struct ResultPageCursor {
    pub run_id: String,
    pub command_id: String,
    pub collection: ResultCollection,
}

/// Identify a typed result collection without interpreting adapter-owned identifiers.
#[derive(Clone, Copy, Debug, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum ResultCollection {
    Cases,
    NotFound,
    Diagnostics,
    Targets,
    Artifacts,
    Files,
}

#[derive(Deserialize, JsonSchema, Serialize)]
#[serde(deny_unknown_fields)]
pub struct DetailRequest {
    pub run_id: String,
    #[serde(default)]
    pub cursor: DetailCursor,
    #[serde(default)]
    pub stream: OutputStream,
    #[serde(default)]
    pub results: bool,
    #[serde(default)]
    pub case: Option<super::adapter::TestItemId>,
}
#[derive(Clone, Debug, Deserialize, schemars::JsonSchema)]
#[serde(deny_unknown_fields)]
/// Captures one helper change with its previously inspected content identity.
pub struct CheckHelper {
    pub path: String,
    pub source: String,
    pub expected_digest: Option<String>,
}

#[derive(Clone, Debug, Deserialize, schemars::JsonSchema)]
#[serde(deny_unknown_fields)]
/// Publishes only check settings and explicitly captured managed helper files.
pub struct ConfigureChecks {
    pub expected_revision: String,
    pub config: Vec<super::explicit::Definition>,
    #[serde(default)]
    pub helpers: Vec<CheckHelper>,
}
