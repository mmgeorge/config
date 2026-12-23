/// Dispatch an accepted plan call to its owning tool.
pub(in crate::session::tools) async fn execute(
    runtime: &mut crate::session::tools::runtime::ControlToolRuntime,
    invocation: crate::session::tools::ControlToolInvocation,
    output: crate::session::provider::ProviderCompletion,
) -> crate::session::tools::ToolResult<crate::session::tools::ControlToolResult> {
    match invocation.request.name() {
        super::submit::NAME => super::submit::execute(runtime, invocation, output).await,
        super::complete::NAME => super::complete::execute(runtime, invocation, output).await,
        super::status::NAME => super::status::execute(runtime, invocation, output).await,
        super::capture::NAME => super::capture::execute(runtime, invocation, output).await,
        name => crate::session::tools::error::bail!("unknown plan tool: {name}"),
    }
}

/// Record plan submissions and status queries for provider-neutral replay.
pub(in crate::session::tools) fn record(
    invocation: &crate::session::tools::ControlToolInvocation,
    output: &mut crate::session::provider::ProviderCompletion,
) -> crate::session::tools::ToolResult<()> {
    match invocation.request.name() {
        super::submit::NAME => super::submit::record(invocation, output),
        super::status::NAME => super::status::record(invocation, output),
        _ => Ok(()),
    }
}
