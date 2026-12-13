use crate::tools::error::ToolContext;
pub(super) use forge_tools::plan::STATUS as NAME;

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
    let input: forge_tools::plan::Status = crate::tools::invocation::decode_arguments(invocation)?;
    output.plan_read = Some(input.plan_id);
    output.structured_plan = true;
    Ok(())
}
