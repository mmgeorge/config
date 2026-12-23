use super::error::ToolContext;
use super::runtime::ControlToolRuntime;
use super::{ControlToolInvocation, ControlToolResult, ToolResult};

pub(crate) use forge_tools::checks::is_tool;

/// Execute an admitted checks operation in its authenticated scope.
pub(super) async fn execute(
    runtime: &mut ControlToolRuntime,
    invocation: ControlToolInvocation,
) -> ToolResult<ControlToolResult> {
    let scope = runtime
        .context
        .checks
        .as_ref()
        .context("check tools require an authenticated root interaction")?;
    let name = invocation.request.name();
    let arguments = invocation.request.deserializer();
    let message = if name == forge_tools::checks::RUN {
        let identity = invocation
            .call_id
            .context("check_run requires authenticated tool-call identity")?;
        scope
            .invoke_with_identity(name, arguments, identity)
            .await?
    } else {
        scope.invoke(name, arguments).await?
    };
    Ok(ControlToolResult {
        effect: None,
        message,
    })
}
