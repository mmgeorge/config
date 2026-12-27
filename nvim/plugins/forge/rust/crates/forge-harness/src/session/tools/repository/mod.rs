use super::{ToolInvocation, ToolOutput, ToolResult, ToolRuntime, error::ToolErrorContext};

mod scope;

pub(crate) use {
  forge_tools::repository::is_tool,
  scope::{RepositoryToolLease, RepositoryToolScope},
};

/// Execute an admitted repository operation in its authenticated scope.
pub(super) async fn execute(
  runtime: &mut ToolRuntime,
  invocation: ToolInvocation,
) -> ToolResult<ToolOutput> {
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
