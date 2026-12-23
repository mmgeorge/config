/// Dispatch an accepted plan call to its owning tool.
pub(in crate::session::tools) async fn execute(
    runtime: &mut crate::session::tools::runtime::ControlToolRuntime,
    invocation: crate::session::tools::ControlToolInvocation,
) -> crate::session::tools::ToolResult<crate::session::tools::ControlToolResult> {
    match invocation.request.name() {
        super::submit::NAME => super::submit::execute(runtime, invocation).await,
        super::complete::NAME => super::complete::execute(runtime, invocation).await,
        super::status::NAME => super::status::execute(runtime, invocation).await,
        super::capture::NAME => super::capture::execute(runtime, invocation).await,
        name => crate::session::tools::error::bail!("unknown plan tool: {name}"),
    }
}
