use super::error::ToolErrorContext;
use super::{ToolInvocation, ToolOutput, ToolRuntime, ToolResult};

mod changes;
mod diagnostics;
mod mutation_error;
mod rename;
mod render;
use forge_tools::lsp::request;
mod service;
mod transaction;
mod work;

pub(crate) use changes::HostFileChange;
pub(crate) use forge_tools::lsp::is_tool;
pub(crate) use rename::{allowed_mode, is_mutation};
pub(crate) use service::{LspLease, LspScope, LspService};
pub(crate) use work::MutationWork;

/// Execute an admitted LSP operation in its authenticated scope.
pub(super) async fn execute(
    runtime: &mut ToolRuntime,
    invocation: ToolInvocation,
) -> ToolResult<ToolOutput> {
    let name = invocation.request.name();
    if is_mutation(name) {
        return Box::pin(rename::execute(runtime, invocation)).await;
    }
    if name == forge_tools::lsp::DIAGNOSTICS {
        return diagnostics::execute(runtime, invocation).await;
    }

    let scope = runtime
        .context
        .lsp
        .as_ref()
        .context("LSP tools require an enabled active editor interaction")?;
    let arguments = invocation
        .request
        .decode_lsp()
        .context("invalid_argument")?;
    let message = scope.query(arguments).await?;
    Ok(ToolOutput::text(message))
}
