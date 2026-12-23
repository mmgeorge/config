use super::error::ToolContext;
use super::runtime::ControlToolRuntime;
use super::{ControlToolInvocation, ControlToolResult, ToolResult};

mod scope;

pub(crate) use forge_tools::repository::is_tool;
pub(crate) use scope::RepositoryToolLease;
pub use scope::RepositoryToolScope;

/// Execute an admitted repository operation in its authenticated scope.
pub(super) async fn execute(
    runtime: &mut ControlToolRuntime,
    invocation: ControlToolInvocation,
) -> ToolResult<ControlToolResult> {
    let scope = runtime
        .context
        .repository
        .as_ref()
        .context("repository inspection requires an authenticated active interaction")?;
    scope
        .invoke(invocation.request.name(), &invocation)
        .await
        .map_err(Into::into)
}
