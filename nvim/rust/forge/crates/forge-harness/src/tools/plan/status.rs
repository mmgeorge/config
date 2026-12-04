use crate::tools::ControlToolDefinition;
use crate::tools::error::{ToolContext, ToolResult as Result};
use crate::tools::schema::strict_object_input_schema;
use crate::tools::schema::string_schema;

pub(super) const NAME: &str = "plan_status";

/// Describe the plan_status tool and its accepted inputs.
pub(super) fn definition() -> ControlToolDefinition {
    ControlToolDefinition {
        name: NAME,
        description: "Show the plan ID, editable directory, and proposal inventory. Supply plan_id.",
        input_schema: strict_object_input_schema(vec![("plan_id", string_schema())], &["plan_id"]),
    }
}

/// Execute plan_status within the current turn authority.
pub(super) async fn execute(
    runtime: &mut crate::tools::runtime::ControlToolRuntime,
    _invocation: crate::tools::ControlToolInvocation,
    output: crate::provider::ProviderCompletion,
) -> crate::tools::ToolResult<crate::tools::ControlToolResult> {
    runtime.require_readable_plan()?;
    let document = runtime
        .plan_document
        .clone()
        .context("plan status has no active canonical document")?;
    let requested = output
        .plan_read
        .as_deref()
        .context("plan status did not produce a plan ID")?;
    if requested != document.plan_id {
        return Err(crate::tools::ToolError::PlanIdMismatch {
            requested: requested.into(),
            active: document.plan_id.clone(),
        });
    }
    let scope = runtime
        .context
        .plan_authoring
        .as_ref()
        .context("the task has no editable planning directory")?;
    Ok(crate::tools::ControlToolResult {
        invocation: None,
        message: scope.status()?,
    })
}

/// Decode the plan identity for status inspection.
pub(super) fn record(
    invocation: &crate::tools::ControlToolInvocation,
    output: &mut crate::provider::ProviderCompletion,
) -> crate::tools::ToolResult<()> {
    output.plan_read = invocation.arguments["plan_id"].as_str().map(str::to_owned);
    output.structured_plan = output.plan_read.is_some();
    Ok(())
}
