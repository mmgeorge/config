use crate::tools::error::ToolContext;
pub(super) use forge_tools::checks::DEFINITION_DETAILS as NAME;

/// Execute checks_definition_details within the current turn authority.
pub(super) async fn execute(
    runtime: &mut crate::tools::runtime::ControlToolRuntime,
    invocation: crate::tools::ControlToolInvocation,
    _output: crate::provider::ProviderCompletion,
) -> crate::tools::ToolResult<crate::tools::ControlToolResult> {
    let scope = runtime
        .context
        .checks
        .as_ref()
        .context("check tools require an authenticated root interaction")?;
    let message = scope
        .invoke(NAME, invocation.request.deserializer())
        .await?;
    Ok(crate::tools::ControlToolResult {
        effect: None,
        message,
    })
}
