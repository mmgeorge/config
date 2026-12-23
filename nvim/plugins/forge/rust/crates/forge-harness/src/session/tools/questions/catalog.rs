/// Dispatch an accepted questions call to its owning tool.
pub(in crate::session::tools) async fn execute(
    runtime: &mut crate::session::tools::runtime::ControlToolRuntime,
    invocation: crate::session::tools::ControlToolInvocation,
) -> crate::session::tools::ToolResult<crate::session::tools::ControlToolResult> {
    match invocation.request.name() {
        super::ask::NAME => super::ask::execute(runtime, invocation).await,
        super::reply::NAME => super::reply::execute(runtime, invocation).await,
        super::revise::NAME => super::revise::execute(runtime, invocation).await,
        super::withdraw::NAME => super::withdraw::execute(runtime, invocation).await,
        name => crate::session::tools::error::bail!("unknown questions tool: {name}"),
    }
}
