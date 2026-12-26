use super::CheckCategory;
use crate::error::Result;
use schemars::JsonSchema;
use serde::{Deserialize, Serialize};

#[derive(Clone, Debug, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
/// Describes a proposed command without recording it as an executed check.
pub struct CheckPreview {
    /// Saved definition identity used to correlate preview and execution.
    pub id: String,
    /// Execution stage shown before the command.
    pub category: CheckCategory,
    /// Command template configured for the selected scope.
    pub command: String,
    /// Selected scope as JSON.
    pub reason: String,
}

/// Preview a plan's check invocations without starting them.
pub fn preview(
    definitions: &[crate::explicit::Definition],
    invocations: &[crate::explicit::Invocation],
) -> Result<Vec<CheckPreview>> {
    invocations
        .iter()
        .map(|invocation| {
            let definition = definitions
                .iter()
                .find(|definition| definition.name() == invocation.check)
                .ok_or_else(|| {
                    crate::error::rejected!("unknown planned check: {}", invocation.check)
                })?;
            Ok(CheckPreview {
                id: invocation.check.clone(),
                category: definition.category(),
                command: definition.template(invocation)?,
                reason: serde_json::to_string(&invocation.select)?,
            })
        })
        .collect()
}
