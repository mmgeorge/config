/// Dispatch an accepted plan call to its owning tool.
pub(in crate::tools) async fn execute(
    runtime: &mut crate::tools::runtime::ControlToolRuntime,
    invocation: crate::tools::ControlToolInvocation,
    output: crate::provider::ProviderCompletion,
) -> crate::tools::ToolResult<crate::tools::ControlToolResult> {
    match invocation.request.name() {
        super::submit::NAME => super::submit::execute(runtime, invocation, output).await,
        super::complete::NAME => super::complete::execute(runtime, invocation, output).await,
        super::status::NAME => super::status::execute(runtime, invocation, output).await,
        super::capture::NAME => super::capture::execute(runtime, invocation, output).await,
        name => crate::tools::error::bail!("unknown plan tool: {name}"),
    }
}

/// Record plan submissions and status queries for provider-neutral replay.
pub(in crate::tools) fn record(
    invocation: &crate::tools::ControlToolInvocation,
    output: &mut crate::provider::ProviderCompletion,
) -> crate::tools::ToolResult<()> {
    match invocation.request.name() {
        super::submit::NAME => super::submit::record(invocation, output),
        super::status::NAME => super::status::record(invocation, output),
        _ => Ok(()),
    }
}
