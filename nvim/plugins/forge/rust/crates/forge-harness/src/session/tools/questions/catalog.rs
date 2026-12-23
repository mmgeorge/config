/// Dispatch an accepted questions call to its owning tool.
pub(in crate::session::tools) async fn execute(
    runtime: &mut crate::session::tools::runtime::ControlToolRuntime,
    invocation: crate::session::tools::ControlToolInvocation,
    output: crate::session::provider::ProviderCompletion,
) -> crate::session::tools::ToolResult<crate::session::tools::ControlToolResult> {
    match invocation.request.name() {
        super::ask::NAME => super::ask::execute(runtime, invocation, output).await,
        super::reply::NAME => super::reply::execute(runtime, invocation, output).await,
        super::revise::NAME => super::revise::execute(runtime, invocation, output).await,
        super::withdraw::NAME => super::withdraw::execute(runtime, invocation, output).await,
        name => crate::session::tools::error::bail!("unknown questions tool: {name}"),
    }
}

/// Question mutations commit through their owner rather than deferred completion fields.
pub(in crate::session::tools) fn record(
    _invocation: &crate::session::tools::ControlToolInvocation,
    _output: &mut crate::session::provider::ProviderCompletion,
) -> crate::session::tools::ToolResult<()> {
    Ok(())
}
