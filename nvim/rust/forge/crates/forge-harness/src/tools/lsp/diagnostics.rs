use crate::tools::error::ToolContext;
pub(super) use forge_tools::lsp::DIAGNOSTICS as NAME;

/// Execute lsp_diagnostics within the current turn authority.
pub(super) async fn execute(
    runtime: &mut crate::tools::runtime::ControlToolRuntime,
    invocation: crate::tools::ControlToolInvocation,
    _output: crate::provider::ProviderCompletion,
) -> crate::tools::ToolResult<crate::tools::ControlToolResult> {
    let scope = runtime
        .context
        .lsp
        .as_ref()
        .context("LSP tools require an enabled active editor interaction")?;
    let arguments =
        super::request::Arguments::parse(NAME, invocation.arguments).context("invalid_argument")?;
    let diagnostic_paths = match (&arguments.path, &runtime.context.repository) {
        (None, Some(repository)) => repository.diagnostic_paths().await?,
        (Some(path), Some(repository)) if scope.workspace.join(path).is_dir() => {
            repository.diagnostic_paths().await?
        }
        _ => Vec::new(),
    };
    let message = scope
        .query_with_diagnostics(arguments, diagnostic_paths)
        .await?;
    Ok(crate::tools::ControlToolResult {
        invocation: None,
        message,
    })
}
