/// Dispatch an accepted repository call to its owning tool.
pub(in crate::tools) async fn execute(
    runtime: &mut crate::tools::runtime::ControlToolRuntime,
    invocation: crate::tools::ControlToolInvocation,
    output: crate::provider::ProviderCompletion,
) -> crate::tools::ToolResult<crate::tools::ControlToolResult> {
    match invocation.request.name() {
        super::status::NAME => super::status::execute(runtime, invocation, output).await,
        super::changed_paths::NAME => {
            super::changed_paths::execute(runtime, invocation, output).await
        }
        super::diff::NAME => super::diff::execute(runtime, invocation, output).await,
        super::file_diff::NAME => super::file_diff::execute(runtime, invocation, output).await,
        name => crate::tools::error::bail!("unknown repository tool: {name}"),
    }
}

/// Record repository completion fields for provider-neutral replay.
pub(in crate::tools) fn record(
    invocation: &crate::tools::ControlToolInvocation,
    _output: &mut crate::provider::ProviderCompletion,
) -> crate::tools::ToolResult<()> {
    let _ = invocation;
    Ok(())
}
