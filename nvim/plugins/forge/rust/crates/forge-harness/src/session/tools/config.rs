use crate::session::tools::error::ToolContext;
pub(super) use forge_tools::config::NAME;
/// Execute harness_config within the current turn authority.
pub(in crate::session::tools) async fn execute(
    runtime: &mut crate::session::tools::runtime::ControlToolRuntime,
    invocation: crate::session::tools::ControlToolInvocation,
    _output: crate::session::provider::ProviderCompletion,
) -> crate::session::tools::ToolResult<crate::session::tools::ControlToolResult> {
    let scope = runtime
        .context
        .harness
        .as_ref()
        .context("Harness inspection requires an authenticated root interaction")?;
    Ok(scope.invoke(NAME, &invocation).await?)
}
