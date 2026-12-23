pub(super) use forge_tools::goals::STATUS as NAME;

/// Execute goals_status within the current turn authority.
pub(super) async fn execute(
    _runtime: &mut crate::session::tools::runtime::ControlToolRuntime,
    _invocation: crate::session::tools::ControlToolInvocation,
) -> crate::session::tools::ToolResult<crate::session::tools::ControlToolResult> {
    Ok(crate::session::tools::ControlToolResult {
        effect: Some(crate::session::tools::runtime::ControlEffect::Progress),
        message: "Goal control accepted".into(),
    })
}
