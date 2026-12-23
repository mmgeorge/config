use crate::session::tools::error::ToolContext;
pub(super) use forge_tools::plan::STATUS as NAME;

/// Execute plan_status within the current turn authority.
pub(super) async fn execute(
    runtime: &mut crate::session::tools::runtime::ControlToolRuntime,
    invocation: crate::session::tools::ControlToolInvocation,
) -> crate::session::tools::ToolResult<crate::session::tools::ControlToolResult> {
    let input: forge_tools::plan::Status =
        crate::session::tools::invocation::decode_arguments(&invocation)?;
    runtime.require_readable_plan()?;
    let document = runtime
        .plan_document
        .as_ref()
        .context("plan status has no active canonical document")?;
    if input.plan_id != document.plan_id {
        return Err(crate::session::tools::ToolError::PlanIdMismatch {
            requested: input.plan_id,
            active: document.plan_id.clone(),
        });
    }
    let scope = runtime
        .context
        .plan_authoring
        .as_ref()
        .context("the task has no editable planning directory")?;
    Ok(crate::session::tools::ControlToolResult {
        effect: None,
        message: scope.status()?,
    })
}
