use crate::session::tools::error::ToolContext;

/// Execute lsp_diagnostics within the current turn authority.
pub(super) async fn execute(
    runtime: &mut crate::session::tools::runtime::ControlToolRuntime,
    invocation: crate::session::tools::ControlToolInvocation,
) -> crate::session::tools::ToolResult<crate::session::tools::ControlToolResult> {
    let scope = runtime
        .context
        .lsp
        .as_ref()
        .context("LSP tools require an enabled active editor interaction")?;
    let arguments = invocation
        .request
        .decode_lsp()
        .context("invalid_argument")?;
    let diagnostic_paths = match (&arguments.input.path, &runtime.context.repository) {
        (None, Some(repository)) => repository.diagnostic_paths().await?,
        (Some(path), Some(repository)) if scope.workspace.join(path).is_dir() => {
            repository.diagnostic_paths().await?
        }
        _ => Vec::new(),
    };
    let message = scope
        .query_with_diagnostics(arguments, diagnostic_paths)
        .await?;
    Ok(crate::session::tools::ControlToolResult {
        effect: None,
        message,
    })
}
