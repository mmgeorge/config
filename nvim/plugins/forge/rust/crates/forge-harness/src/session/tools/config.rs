use super::error::ToolContext;
use super::{ControlToolInvocation, ControlToolResult, ControlToolRuntime, ToolResult};
pub(super) use forge_tools::config::NAME;
/// Execute harness_config within the current turn authority.
pub(in crate::session::tools) async fn execute(
    runtime: &mut ControlToolRuntime,
    invocation: ControlToolInvocation,
) -> ToolResult<ControlToolResult> {
    let scope = runtime
        .context
        .harness
        .as_ref()
        .context("Harness inspection requires an authenticated root interaction")?;
    Ok(scope.invoke(NAME, &invocation).await?)
}
