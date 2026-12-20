use crate::{ControlToolDefinition, schema::input_schema};
use schemars::JsonSchema;
use serde::{Deserialize, Serialize};

/// Propose a Forge report for explicit user review.
pub const CREATE: &str = "report_create";

/// Choose a report directory and review title.
#[derive(Clone, Copy, Debug, Deserialize, JsonSchema, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum Kind {
    Bug,
    Feat,
}

/// Supply the exact Markdown draft to review and save.
#[derive(Debug, Deserialize, JsonSchema, Serialize)]
#[serde(deny_unknown_fields)]
pub struct Create {
    /// Bug report (`bug`) or feature request (`feat`).
    pub kind: Kind,
    /// A descriptive snake_case filename ending in .md, without directory components.
    #[schemars(regex(pattern = r"^[a-z0-9]+(?:_[a-z0-9]+)*\.md$"))]
    pub name: String,
    /// Complete, self-contained Markdown. Remove credentials, private project details and transcripts.
    #[schemars(length(min = 1))]
    pub content: String,
}

/// Get the provider-neutral report creation contract.
pub(crate) fn definition() -> ControlToolDefinition {
    ControlToolDefinition {
        name: CREATE,
        description: "Open a rendered review of a Forge bug report or feature request. Save the exact Markdown under the Forge configuration directory only after the user submits the review, and return its path. Existing reports are preserved. Use only when the user asks to file a Forge report.",
        input_schema: input_schema::<Create>(),
    }
}
