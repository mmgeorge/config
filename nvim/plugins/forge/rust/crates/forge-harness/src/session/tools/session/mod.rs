use super::error::ToolContext;
use super::runtime::ControlToolRuntime;
use super::{ControlToolInvocation, ControlToolResult, ToolResult};

mod inspection;
mod logs;
mod page;

pub(crate) use forge_tools::session::is_tool;
pub(crate) use inspection::{HarnessInspectionScope, InspectionLease};

/// Execute an admitted session operation in its authenticated scope.
pub(super) async fn execute(
    runtime: &mut ControlToolRuntime,
    invocation: ControlToolInvocation,
) -> ToolResult<ControlToolResult> {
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
