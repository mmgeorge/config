/// Dispatch an accepted checks call to its owning tool.
pub(in crate::tools) async fn execute(
    runtime: &mut crate::tools::runtime::ControlToolRuntime,
    invocation: crate::tools::ControlToolInvocation,
    output: crate::provider::ProviderCompletion,
) -> crate::tools::ToolResult<crate::tools::ControlToolResult> {
    match invocation.request.name() {
        super::definition_list::NAME => {
            super::definition_list::execute(runtime, invocation, output).await
        }
        super::definition_details::NAME => {
            super::definition_details::execute(runtime, invocation, output).await
        }
        super::definition_edit::NAME => {
            super::definition_edit::execute(runtime, invocation, output).await
        }
        super::run::NAME => super::run::execute(runtime, invocation, output).await,
        super::status::NAME => super::status::execute(runtime, invocation, output).await,
        super::list::NAME => super::list::execute(runtime, invocation, output).await,
        super::detail::NAME => super::detail::execute(runtime, invocation, output).await,
        super::cancel::NAME => super::cancel::execute(runtime, invocation, output).await,
        name => crate::tools::error::bail!("unknown checks tool: {name}"),
    }
}

/// Record checks completion fields for provider-neutral replay.
pub(in crate::tools) fn record(
    invocation: &crate::tools::ControlToolInvocation,
    _output: &mut crate::provider::ProviderCompletion,
) -> crate::tools::ToolResult<()> {
    let _ = invocation;
    Ok(())
}
