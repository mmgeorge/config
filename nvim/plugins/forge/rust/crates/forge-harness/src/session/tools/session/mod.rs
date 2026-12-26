use super::error::ToolErrorContext;
use super::{ToolInvocation, ToolOutput, ToolResult, ToolRuntime};

mod inspection;
mod logs;
mod page;

pub(crate) use forge_tools::session::is_tool;
pub(crate) use inspection::{HarnessInspectionScope, InspectionLease};

/// Execute an admitted session operation in its authenticated scope.
pub(super) async fn execute(
    runtime: &mut ToolRuntime,
    invocation: ToolInvocation,
) -> ToolResult<ToolOutput> {
    let scope = runtime
        .context
        .harness
        .as_ref()
        .context("Harness inspection requires an authenticated root interaction")?;
    scope
        .invoke(invocation.request.name(), &invocation)
        .await
        .map_err(Into::into)
}
