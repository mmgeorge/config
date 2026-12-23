/// Dispatch an accepted goals call to its owning tool.
pub(in crate::session::tools) async fn execute(
    runtime: &mut crate::session::tools::runtime::ControlToolRuntime,
    invocation: crate::session::tools::ControlToolInvocation,
    output: crate::session::provider::ProviderCompletion,
) -> crate::session::tools::ToolResult<crate::session::tools::ControlToolResult> {
    match invocation.request.name() {
        super::complete::NAME => super::complete::execute(runtime, invocation, output).await,
        super::blocked::NAME => super::blocked::execute(runtime, invocation, output).await,
        super::status::NAME => super::status::execute(runtime, invocation, output).await,
        name => crate::session::tools::error::bail!("unknown goals tool: {name}"),
    }
}

/// Record goals completion fields for provider-neutral replay.
pub(in crate::session::tools) fn record(
    invocation: &crate::session::tools::ControlToolInvocation,
    output: &mut crate::session::provider::ProviderCompletion,
) -> crate::session::tools::ToolResult<()> {
    match invocation.request.name() {
        super::complete::NAME => super::complete::record(invocation, output),
        super::blocked::NAME => super::blocked::record(invocation, output),
        super::status::NAME => super::status::record(invocation, output),
        _ => Ok(()),
    }
}
