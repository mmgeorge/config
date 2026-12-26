use super::error::ToolErrorContext;
use super::{ToolInvocation, ToolOutput, ToolResult, ToolRuntime};

pub(crate) use forge_tools::checks::is_tool;

/// Execute an admitted checks operation in its authenticated scope.
pub(super) async fn execute(
    runtime: &mut ToolRuntime,
    invocation: ToolInvocation,
) -> ToolResult<ToolOutput> {
    let scope = runtime
        .context
        .checks
        .as_ref()
        .context("check tools require an authenticated root interaction")?;
    let name = invocation.request.name();
    let arguments = invocation.request.deserializer();
    Ok(ToolOutput::text(scope.invoke(name, arguments).await?))
}
