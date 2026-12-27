//! Decode checkpoint requests and queue rollback commands.
use super::*;
use crate::protocol::rollback::{ApplyRollback, PrepareRollback, RestorePreview, RestoreResult};
use crate::session::command::{Command, CommandId, CommandOutcome, CommandRequest};
use crate::session::rollback::{
    PreparedRollbackToken, RollbackCommand, RollbackOutcome, RollbackSelection,
};
use serde::Deserialize;

/// Queue a rollback command and reply with its result.
pub(super) async fn apply(
    handle: &SessionHandle,
    request: &Request,
    method: RuntimeMethod,
    sink: &MessageSender,
) -> Result<()> {
    let id = CommandId::new(
        OperationIdentity::deserialize(&request.params)?
            .operation_id
            .unwrap_or_else(|| uuid::Uuid::new_v4().to_string()),
    )?;
    let selected = capture_rollback(handle, method, request).await?;
    let command = Command::Rollback(crate::session::rollback_job::capture_rollback(&*handle.session.lock().await, &selected)?);
    let result = handle
        .execute_command(CommandRequest { id, command }, sink)
        .await;
    let response = match result {
        Ok(result) => {
            let body = match &result.outcome {
                CommandOutcome::Rollback(outcome) => rollback_response(outcome),
                _ => crate::error::bail!("session returned an outcome for a different command"),
            };
            Response::success(request.id, body)?
        }
        Err(error) => Response::failure(request.id, error.code(), error.to_string()),
    };
    sink.send_control_response(response).await?;
    Ok(())
}

/// Capture the preview, exchange or restore journal the request selects.
async fn capture_rollback(
    handle: &SessionHandle,
    method: RuntimeMethod,
    request: &Request,
) -> Result<RollbackCommand> {
    match method {
        RuntimeMethod::SessionExchangeRollbackPrepare => {
            let input = PrepareRollback::deserialize(&request.params)?;
            ensure!(
                !input.exchange_id.trim().is_empty(),
                "rollback command requires exchange_id"
            );
            let latest = match input.latest_exchange_id {
                Some(latest) => latest,
                None => handle.services.view.latest_rollback_exchange_id()?,
            };
            Ok(RollbackCommand::Prepare(RollbackSelection::new(
                input.exchange_id,
                latest,
            )))
        }
        RuntimeMethod::SessionExchangeRollbackApply => {
            let target = RollbackTarget::deserialize(&request.params)?;
            ensure!(
                matches!(
                    target.scope.as_deref(),
                    None | Some("workspace" | "conversation")
                ),
                "unknown rollback scope"
            );
            if target.scope.as_deref() == Some("conversation") {
                return Ok(RollbackCommand::Apply(target.thread_token()?));
            }
            let input = ApplyRollback::deserialize(&request.params)?;
            ensure!(
                !input.preview_id.trim().is_empty(),
                "rollback command requires preview_id"
            );
            Ok(RollbackCommand::Apply(
                crate::session::rollback_job::rollback_token(&*handle.session.lock().await, &input.preview_id)?,
            ))
        }
        RuntimeMethod::SessionExchangeRecovery => {
            let revision = crate::session::rollback_job::restore_revision(&*handle.session.lock().await)?;
            if let Some(expected) = RollbackTarget::deserialize(&request.params)?.preview_id {
                ensure!(expected == revision.preview_id, "restore journal changed");
            }
            match requested_action(request) {
                Some("continue") => Ok(RollbackCommand::ResumeRestore(revision)),
                Some("undo") => Ok(RollbackCommand::PrepareUndoRestore(revision)),
                _ => crate::error::bail!("recovery status is read-only"),
            }
        }
        _ => crate::error::bail!("unsupported rollback request"),
    }
}

/// Identities a rollback or recovery request selects.
#[derive(Deserialize)]
struct RollbackTarget {
    #[serde(default, deserialize_with = "advisory")]
    scope: Option<String>,
    #[serde(default, deserialize_with = "advisory")]
    exchange_id: Option<String>,
    #[serde(default, deserialize_with = "advisory")]
    latest_exchange_id: Option<String>,
    #[serde(default, deserialize_with = "advisory")]
    preview_id: Option<String>,
}

impl RollbackTarget {
    fn thread_token(self) -> Result<PreparedRollbackToken> {
        ensure!(
            self.scope.as_deref() == Some("conversation"),
            "undo requires conversation rollback scope"
        );
        Ok(PreparedRollbackToken::Thread {
            selection: RollbackSelection::new(
                text(self.exchange_id, "exchange_id")?,
                text(self.latest_exchange_id, "latest_exchange_id")?,
            ),
        })
    }
}

#[derive(serde::Serialize)]
#[serde(untagged)]
pub(super) enum RollbackReply {
    Preview(RestorePreview),
    Restored(RestoreResult),
}

/// Encode the rollback preview or restore result for the editor.
fn rollback_response(outcome: &RollbackOutcome) -> RollbackReply {
    match outcome {
        RollbackOutcome::Prepared {
            token,
            files,
            warnings,
        } => {
            let PreparedRollbackToken::Workspace { preview_id, .. } = token else {
                unreachable!("only workspace preparation returns a preview")
            };
            RollbackReply::Preview(RestorePreview::page(preview_id, *files, warnings, 0))
        }
        RollbackOutcome::Restored => RollbackReply::Restored(RestoreResult { restored: true }),
    }
}

/// Require nonempty transport identity or content at the adapter boundary.
fn text(value: Option<String>, field: &str) -> Result<String> {
    value
        .filter(|text| !text.trim().is_empty())
        .with_context(|| format!("rollback command requires {field}"))
}
