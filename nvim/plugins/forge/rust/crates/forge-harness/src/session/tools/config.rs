use super::error::ToolErrorContext;
use super::{ToolInvocation, ToolOutput, ToolRuntime, ToolResult};
pub(super) use forge_tools::config::NAME;
/// Execute harness_config within the current turn authority.
pub(in crate::session::tools) async fn execute(
    runtime: &mut ToolRuntime,
    invocation: ToolInvocation,
) -> ToolResult<ToolOutput> {
    let scope = runtime
        .context
        .harness
        .as_ref()
        .context("Harness inspection requires an authenticated root interaction")?;
    Ok(scope.invoke(NAME, &invocation).await?)
}
