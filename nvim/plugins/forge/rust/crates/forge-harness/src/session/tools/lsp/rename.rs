use std::sync::Arc;

use super::mutation_error::{MutationError, Result};
use forge_provider_api::permissions::PermissionTarget;
use forge_tools::lsp::rename::Request;

use super::service::LspScope;
use super::transaction::{Transaction, resolve};
use crate::session::tools::{
    ChildToolTarget, ToolContext, ToolInvocation, ToolOutput, ToolResult, ToolRuntime,
};
pub(crate) use forge_tools::lsp::is_mutation;

/// Offer rename tools only in modes that can change files.
pub(crate) fn allowed_mode(mode: crate::session::provider::PromptMode) -> bool {
    use crate::session::provider::PromptMode;
    match mode {
        PromptMode::Chat
        | PromptMode::ExecutePlan
        | PromptMode::Goal
        | PromptMode::RequestChanges => true,
        PromptMode::Plan | PromptMode::PlanDiscussion => false,
    }
}

/// Keep editor holds paired with release across errors and caller cancellation.
pub(super) struct EditorHold {
    pub(super) scope: Arc<LspScope>,
    pub(super) id: String,
    pub(super) committed: bool,
}

impl Drop for EditorHold {
    fn drop(&mut self) {
        self.scope.release_mutation(&self.id, self.committed);
    }
}

/// Prepare one rename, ask to write every file it changes, then commit exactly that edit.
pub(super) async fn execute(
    runtime: &mut ToolRuntime,
    invocation: ToolInvocation,
) -> ToolResult<ToolOutput> {
    let scope = runtime.context.lsp.clone().ok_or(MutationError::Access(
        "LSP tools require an enabled active editor interaction",
    ))?;
    let child = invocation.child;
    let original_scope = match &child {
        Some(child) => child.sink.scope().invocation(),
        None => runtime.context.invocation.as_ref(),
    }
    .cloned()
    .ok_or(MutationError::Access(
        "Rename requires its original authenticated host invocation.",
    ))?;
    let native_item_id = child.as_ref().and(invocation.item_id);
    let call_id = invocation.call_id;
    let mut request = invocation
        .request
        .decode_rename()
        .map_err(MutationError::from)?;
    scope.access.check().map_err(MutationError::Service)?;
    // Every session of this editor shares the lock, and approval can keep it for as long as the
    // user takes, so a second rename must not wait silently behind it.
    let guard = scope
        .service
        .mutations
        .clone()
        .try_lock_owned()
        .map_err(|_| MutationError::Busy)?;
    let title = title(&request);
    resolve_request(
        &runtime.context,
        child.as_ref(),
        &scope,
        &mut request,
        &title,
    )
    .await?;
    let id = uuid::Uuid::new_v4().to_string();
    let hold = EditorHold {
        scope: scope.clone(),
        id: id.clone(),
        committed: false,
    };
    let prepared = scope.mutation_request(&id, request).await?;
    let preparing = scope.clone();
    let transaction =
        tokio::task::spawn_blocking(move || Transaction::prepare(&preparing.access, prepared))
            .await
            .map_err(MutationError::Worker)??;
    approve(&runtime.context, child.as_ref(), &transaction, &title).await?;
    let updates = runtime.context.turn_updates.clone();
    let live = runtime.context.tool_callbacks.clone();
    let live_scope = original_scope.clone();
    let live_call = call_id.clone();
    // The worker owns both guards: dropping the provider future cannot release buffers during a write.
    let (result, batch) = runtime
        .lsp_mutations
        .run(
            move || -> Result<(String, crate::session::provider::TurnUpdate)> {
                let _guard = guard;
                let mut hold = hold;
                let reservation = transaction.commit(&scope)?;
                hold.committed = true;
                let mut report = crate::session::provider::TurnReport::default();
                report.host_file_changes.push(super::HostFileChange {
                    reservation: Some(std::sync::Arc::new(reservation)),
                    scope: original_scope,
                    call_id,
                    native_item_id,
                    changes: transaction.changes(),
                });
                report.native.evidence.workspace_changed = transaction.changed();
                report.native.evidence.tool_called = true;
                let batch = updates
                    .record_for_commit(report)
                    .map_err(MutationError::ReportChange)?;
                if let Some(child) = child {
                    child
                        .sink
                        .send_child_file_change(
                            child.binding,
                            batch.report().host_file_changes[0].clone(),
                        )
                        .map_err(MutationError::ReportChange)?;
                }
                Ok((transaction.summary(), batch))
            },
        )
        .await?;
    if let Some(live) = live {
        crate::session::provider::CallbackRequest::send(&live, live_scope, live_call, batch)
            .await
            .map_err(MutationError::ReportChange)?;
    }
    Ok(ToolOutput::text(result))
}

/// Name the rename for the approval prompt.
fn title(request: &Request) -> String {
    match request {
        Request::Symbol {
            target, new_name, ..
        } => match target.symbol() {
            Some(symbol) => format!("LSP rename of {symbol} to {new_name}"),
            None => format!("LSP rename to {new_name}"),
        },
        Request::File {
            old_path, new_path, ..
        } => format!("LSP rename of {old_path} to {new_path}"),
    }
}

/// Give the editor absolute paths, asking to read the files that select the rename.
async fn resolve_request(
    context: &ToolContext,
    child: Option<&ChildToolTarget>,
    scope: &LspScope,
    request: &mut Request,
    title: &str,
) -> ToolResult<()> {
    let resolved = |path: &str| -> Result<String> {
        Ok(resolve(&scope.access, path)?.to_string_lossy().into_owned())
    };
    let (Request::Symbol { workspace, .. } | Request::File { workspace, .. }) = &mut *request;
    let directory = resolved(workspace.path())?;
    if !std::path::Path::new(&directory).is_dir() {
        return Err(MutationError::Argument("workspace path must be an existing directory").into());
    }
    workspace
        .path_replace(directory.clone())
        .map_err(|error| MutationError::Service(error.into()))?;
    let mut reads = vec![PermissionTarget::Read { path: directory }];
    match request {
        Request::Symbol { target, .. } => {
            if let Some(path) = target.path_mut() {
                *path = resolved(path)?;
                reads.push(PermissionTarget::Read { path: path.clone() });
            }
        }
        Request::File {
            old_path, new_path, ..
        } => {
            *old_path = resolved(old_path)?;
            *new_path = resolved(new_path)?;
        }
    }
    context.authorize_files(child, reads, title).await
}

/// Ask to write every file the prepared edit changes, naming the rename and all of its files.
async fn approve(
    context: &ToolContext,
    child: Option<&ChildToolTarget>,
    transaction: &Transaction,
    title: &str,
) -> ToolResult<()> {
    let paths: Vec<String> = transaction
        .changed_paths()
        .iter()
        .map(|path| path.to_string_lossy().into_owned())
        .collect();
    if paths.is_empty() {
        return Ok(());
    }
    let reason = format!("{title}, changing {}", paths.join(", "));
    let writes = paths
        .into_iter()
        .map(|path| PermissionTarget::Write { path })
        .collect();
    context.authorize_files(child, writes, &reason).await
}
