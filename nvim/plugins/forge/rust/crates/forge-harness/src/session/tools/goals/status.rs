pub(super) use forge_tools::goals::STATUS as NAME;

/// Execute goals_status within the current turn authority.
pub(super) async fn execute(
    _runtime: &mut crate::session::tools::runtime::ControlToolRuntime,
    _invocation: crate::session::tools::ControlToolInvocation,
    _output: crate::session::provider::ProviderCompletion,
) -> crate::session::tools::ToolResult<crate::session::tools::ControlToolResult> {
    Ok(crate::session::tools::ControlToolResult {
        effect: Some(crate::session::tools::runtime::ControlEffect::Progress),
        message: "Goal control accepted".into(),
    })
}

/// Decode the tool's replayable completion fields.
pub(super) fn record(
    _invocation: &crate::session::tools::ControlToolInvocation,
    output: &mut crate::session::provider::ProviderCompletion,
) -> crate::session::tools::ToolResult<()> {
    output.evidence.tool_called = true;
    Ok(())
}
