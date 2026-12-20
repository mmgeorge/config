use crate::tools::error::ToolContext;
pub(super) use forge_tools::checks::RUN as NAME;

/// Execute checks_run within the current turn authority.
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
    let identity = invocation
        .call_id
        .context("check_run requires authenticated tool-call identity")?;
    let message = scope
        .invoke_with_identity(NAME, invocation.request.deserializer(), identity)
        .await?;
    Ok(crate::tools::ControlToolResult {
        effect: None,
        message,
    })
}
