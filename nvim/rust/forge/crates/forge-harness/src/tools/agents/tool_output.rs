use crate::tools::error::ToolContext;
pub(super) use forge_tools::agents::TOOL_OUTPUT as NAME;

/// Execute agents_tool_output within the current turn authority.
pub(super) async fn execute(
    runtime: &mut crate::tools::runtime::ControlToolRuntime,
    invocation: crate::tools::ControlToolInvocation,
    _output: crate::provider::ProviderCompletion,
) -> crate::tools::ToolResult<crate::tools::ControlToolResult> {
    let scope = runtime
        .context
        .agent
        .as_ref()
        .context("agent tools require an authenticated active root turn")?;
    let message = scope
        .invoke(NAME, invocation.request.deserializer())
        .await?;
    Ok(crate::tools::ControlToolResult {
        effect: None,
        message,
    })
}
