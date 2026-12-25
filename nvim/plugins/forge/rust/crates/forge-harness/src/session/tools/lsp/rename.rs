use std::sync::Arc;

use super::mutation_error::{MutationError, Result};
use forge_tools::lsp::rename::Request;

use super::service::LspScope;
use crate::session::tools::{ToolInvocation, ToolOutput, ToolRuntime, ToolResult};
pub(crate) use forge_tools::lsp::is_mutation;

/// Exclude mutations from every read-only interaction mode.
pub(crate) fn allowed_mode(mode: crate::session::provider::PromptMode) -> bool {
    use crate::session::provider::PromptMode;
    match mode {
        PromptMode::Chat
        | PromptMode::ExecutePlan
        | PromptMode::Goal
        | PromptMode::RequestChanges => true,
        PromptMode::Background | PromptMode::Plan | PromptMode::PlanDiscussion => false,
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

/// Apply one authorized rename, retaining ownership through commit and rollback.
pub(super) async fn execute(
    runtime: &mut ToolRuntime,
    invocation: ToolInvocation,
) -> ToolResult<ToolOutput> {
    crate::session::tools::error::ensure!(
        allowed_mode(runtime.context.mode) && !runtime.context.question_discussion,
        "access_denied: LSP rename is unavailable in a read-only interaction."
    );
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
    let call_id = invocation.call_id.clone().ok_or(MutationError::Access(
        "Rename requires its original authenticated host call.",
    ))?;
    let request = invocation
        .request
        .decode_rename()
        .map_err(MutationError::from)?;
    let policy = scope
        .access
        .mutation_policy
        .read()
        .map_err(|_| MutationError::Poisoned)?
        .clone()
        .ok_or(MutationError::Access("Rename has no write authority."))?;
    if policy.access.write_access == crate::session::WriteScope::Off {
        return Err(MutationError::Access("Write permissions are disabled.").into());
    }
    scope.access.check().map_err(MutationError::Service)?;
    let guard = scope.service.mutations.clone().lock_owned().await;
    let mut request = request;
    let selection = match &mut request {
        Request::Symbol { workspace, .. } | Request::File { workspace, .. } => workspace,
    };
    let path = super::transaction::authorize(&scope.access, &policy, selection.path(), false)?;
    if !path.is_dir() {
        return Err(MutationError::Argument("workspace path must be an existing directory").into());
    }
    selection
        .path_replace(path.to_string_lossy().into_owned())
        .map_err(|error| MutationError::Service(error.into()))?;
    match &mut request {
        Request::Symbol { target, .. } => {
            if let Some(path) = target.path_mut() {
                *path = super::transaction::authorize(&scope.access, &policy, path, false)?
                    .to_string_lossy()
                    .into_owned();
            }
        }
        Request::File {
            old_path, new_path, ..
        } => {
            *old_path = super::transaction::authorize(&scope.access, &policy, old_path, true)?
                .to_string_lossy()
                .into_owned();
            *new_path = super::transaction::authorize(&scope.access, &policy, new_path, true)?
                .to_string_lossy()
                .into_owned();
        }
    }
    let id = uuid::Uuid::new_v4().to_string();
    let hold = EditorHold {
        scope: scope.clone(),
        id: id.clone(),
        committed: false,
    };
    let prepared = scope.mutation_request(&id, request).await?;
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
                let mut transaction =
                    super::transaction::Transaction::prepare(&scope, &policy, prepared, None)?;
                scope.access.check().map_err(MutationError::Service)?;
                transaction.commit()?;
                hold.committed = true;
                let mut report = crate::session::provider::TurnReport::default();
                report.host_file_changes.push(super::HostFileChange {
                    reservation: Some(std::sync::Arc::new(transaction.reservation())),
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
