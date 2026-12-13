pub(super) use forge_tools::goals::STATUS as NAME;

/// Execute goals_status within the current turn authority.
pub(super) async fn execute(
    _runtime: &mut crate::tools::runtime::ControlToolRuntime,
    invocation: crate::tools::ControlToolInvocation,
    _output: crate::provider::ProviderCompletion,
) -> crate::tools::ToolResult<crate::tools::ControlToolResult> {
    Ok(crate::tools::ControlToolResult {
        invocation: Some(invocation),
        message: "Goal control accepted".into(),
    })
}

/// Decode the tool's replayable completion fields.
pub(super) fn record(
    _invocation: &crate::tools::ControlToolInvocation,
    output: &mut crate::provider::ProviderCompletion,
) -> crate::tools::ToolResult<()> {
    output.evidence.tool_called = true;
    Ok(())
}
