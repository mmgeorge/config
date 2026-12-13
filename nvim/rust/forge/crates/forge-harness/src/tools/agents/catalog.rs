/// Dispatch an accepted agents call to its owning tool.
pub(in crate::tools) async fn execute(
    runtime: &mut crate::tools::runtime::ControlToolRuntime,
    invocation: crate::tools::ControlToolInvocation,
    output: crate::provider::ProviderCompletion,
) -> crate::tools::ToolResult<crate::tools::ControlToolResult> {
    match invocation.request.name() {
        super::spawn::NAME => super::spawn::execute(runtime, invocation, output).await,
        super::send::NAME => super::send::execute(runtime, invocation, output).await,
        super::followup::NAME => super::followup::execute(runtime, invocation, output).await,
        super::interrupt::NAME => super::interrupt::execute(runtime, invocation, output).await,
        super::list::NAME => super::list::execute(runtime, invocation, output).await,
        super::activity::NAME => super::activity::execute(runtime, invocation, output).await,
        super::tool_output::NAME => super::tool_output::execute(runtime, invocation, output).await,
        name => crate::tools::error::bail!("unknown agents tool: {name}"),
    }
}

/// Record agents completion fields for provider-neutral replay.
pub(in crate::tools) fn record(
    invocation: &crate::tools::ControlToolInvocation,
    _output: &mut crate::provider::ProviderCompletion,
) -> crate::tools::ToolResult<()> {
    let _ = invocation;
    Ok(())
}
