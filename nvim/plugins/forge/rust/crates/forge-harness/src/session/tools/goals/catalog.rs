/// Dispatch an accepted goals call to its owning tool.
pub(in crate::session::tools) async fn execute(
    runtime: &mut crate::session::tools::runtime::ControlToolRuntime,
    invocation: crate::session::tools::ControlToolInvocation,
) -> crate::session::tools::ToolResult<crate::session::tools::ControlToolResult> {
    match invocation.request.name() {
        super::complete::NAME => super::complete::execute(runtime, invocation).await,
        super::blocked::NAME => super::blocked::execute(runtime, invocation).await,
        super::status::NAME => super::status::execute(runtime, invocation).await,
        name => crate::session::tools::error::bail!("unknown goals tool: {name}"),
    }
}

/// Build a terminal goal effect from the task permit and call identity admitted by Harness.
pub(super) fn terminal_control(
    invocation: crate::session::tools::ControlToolInvocation,
    termination: crate::session::goals::GoalTermination,
    message: String,
) -> crate::session::tools::ToolResult<crate::session::goals::GoalControl> {
    let permit = invocation.task_permit.ok_or_else(|| {
        crate::session::tools::ToolError::Rejected("goal control requires an admitted task".into())
    })?;
    let call_id = invocation
        .call_id
        .as_ref()
        .map(|id| id.as_str())
        .unwrap_or("legacy");
    Ok(crate::session::goals::GoalControl {
        request_id: format!("goal:{}:{call_id}", permit.revision().as_str()),
        permit,
        termination,
        message,
        refusal: None,
    })
}
