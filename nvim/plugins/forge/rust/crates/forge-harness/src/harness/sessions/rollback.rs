//! Normalize checkpoint aliases into durable owner commands.
use super::*;
use crate::protocol::rollback::{ApplyRollback, PrepareRollback, RestorePreview, RestoreResult};
use crate::session::command::{Command, CommandId, CommandOutcome, CommandRequest, InputControl};
use crate::session::rollback::{
    PreparedRollbackToken, RollbackCommand, RollbackOutcome, RollbackSelection,
};
use serde::Deserialize;

/// Reuse retained intent before capturing mutable preview or journal authority.
pub(super) async fn apply(
    controller: &SessionControl,
    request: &Request,
    method: RuntimeMethod,
    sink: &MessageSender,
) -> Result<()> {
    let id = CommandId::new(
        OperationIdentity::deserialize(&request.params)?
            .id()
            .unwrap_or_else(|| uuid::Uuid::new_v4().to_string()),
    )?;
    let command = if let Some(previous) = controller.executor.command_status(id.clone()).await? {
        let command = previous.request.command;
        let matches = match &command {
            Command::Rollback(command) => rollback_matches(command, method, request)?,
            _ => false,
        };
        ensure!(
            matches,
            "command identity was reused for a different intent"
        );
        command
    } else {
        let command = capture_rollback(controller, method, request).await?;
        Command::Rollback(
            controller
                .session_state
                .lock()
                .await
                .capture_rollback(&command)?,
        )
    };
    let result = controller
        .execute_command(
            CommandRequest {
                id,
                command,
                input_control: InputControl::AtExecution,
            },
            sink,
        )
        .await;
    let response = match result {
        Ok(result) => {
            let body = match &result.outcome {
                CommandOutcome::Rollback(outcome) => rollback_response(outcome),
                _ => crate::error::bail!("owner returned a different command family"),
            };
            #[derive(serde::Serialize)]
            struct Undo {
                id: String,
                operation_id: String,
                #[serde(flatten)]
                state: crate::protocol::CommandCompletionState,
                action: &'static str,
            }
            #[derive(serde::Serialize)]
            struct Completed {
                #[serde(flatten)]
                body: OwnerReply,
                command_result: crate::session::command::CommandResult,
                #[serde(flatten)]
                undo: Option<Undo>,
            }
            let undo = (method == RuntimeMethod::SessionCommandApply).then(|| Undo {
                id: result.id.as_str().to_owned(),
                operation_id: result.id.as_str().to_owned(),
                state: crate::protocol::CommandCompletionState::Completed,
                action: "undo",
            });
            Response::success(
                request.id,
                Completed {
                    body,
                    command_result: result,
                    undo,
                },
            )?
        }
        Err(error) => Response::failure(request.id, error.code(), error.to_string()),
    };
    sink.send_control_response(response).await?;
    Ok(())
}

/// Capture fresh authority only after ruling out a retained command with this identity.
async fn capture_rollback(
    controller: &SessionControl,
    method: RuntimeMethod,
    request: &Request,
) -> Result<RollbackCommand> {
    match method {
        RuntimeMethod::SessionExchangeRollbackPrepare => {
            let input = PrepareRollback::deserialize(&request.params)?;
            ensure!(
                !input.exchange_id.trim().is_empty(),
                "owner command requires exchange_id"
            );
            let latest = match input.latest_exchange_id {
                Some(latest) => latest,
                None => controller.observer.latest_rollback_exchange()?,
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
                return Ok(RollbackCommand::Apply(target.conversation_token()?));
            }
            let input = ApplyRollback::deserialize(&request.params)?;
            ensure!(
                !input.preview_id.trim().is_empty(),
                "owner command requires preview_id"
            );
            Ok(RollbackCommand::Apply(
                controller
                    .session_state
                    .lock()
                    .await
                    .rollback_token(&input.preview_id)?,
            ))
        }
        RuntimeMethod::SessionExchangeRecovery => {
            let revision = controller.session_state.lock().await.restore_revision()?;
            if let Some(expected) = RollbackTarget::deserialize(&request.params)?.preview_id {
                ensure!(expected == revision.preview_id, "restore journal changed");
            }
            match requested_action(request) {
                Some("continue") => Ok(RollbackCommand::ResumeRestore(revision)),
                Some("undo") => Ok(RollbackCommand::PrepareUndoRestore(revision)),
                _ => crate::error::bail!("recovery status is read-only"),
            }
        }
        RuntimeMethod::SessionCommandApply => Ok(RollbackCommand::Apply(
            Undo::deserialize(&request.params)?
                .rollback
                .conversation_token()?,
        )),
        _ => crate::error::bail!("unsupported owner command alias"),
    }
}

#[derive(Deserialize)]
struct Undo {
    rollback: RollbackTarget,
}

/// Project the selected identities without consulting mutable rollback authority.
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
    fn conversation_token(self) -> Result<PreparedRollbackToken> {
        ensure!(
            self.scope.as_deref() == Some("conversation"),
            "undo requires conversation rollback scope"
        );
        Ok(PreparedRollbackToken::Conversation {
            selection: RollbackSelection::new(
                text(self.exchange_id, "exchange_id")?,
                text(self.latest_exchange_id, "latest_exchange_id")?,
            ),
        })
    }

    fn matches(self, selection: &RollbackSelection) -> Result<bool> {
        Ok(self.scope.as_deref() == Some("conversation")
            && selection.exchange_id == text(self.exchange_id, "exchange_id")?
            && selection.latest_exchange_id == text(self.latest_exchange_id, "latest_exchange_id")?)
    }
}

/// Compare retry intent to the captured request without reopening current authority.
fn rollback_matches(
    command: &RollbackCommand,
    method: RuntimeMethod,
    request: &Request,
) -> Result<bool> {
    let target = RollbackTarget::deserialize(&request.params)?;
    Ok(match (command, method) {
        (RollbackCommand::Prepare(selection), RuntimeMethod::SessionExchangeRollbackPrepare) => {
            selection.exchange_id == text(target.exchange_id, "exchange_id")?
                && target
                    .latest_exchange_id
                    .is_none_or(|latest| latest == selection.latest_exchange_id)
        }
        (
            RollbackCommand::Apply(PreparedRollbackToken::Workspace { preview_id, .. }),
            RuntimeMethod::SessionExchangeRollbackApply,
        ) => {
            target.scope.as_deref() != Some("conversation")
                && preview_id == &text(target.preview_id, "preview_id")?
        }
        (
            RollbackCommand::Apply(PreparedRollbackToken::Conversation { selection }),
            RuntimeMethod::SessionExchangeRollbackApply,
        ) => target.matches(selection)?,
        (
            RollbackCommand::Apply(PreparedRollbackToken::Conversation { selection }),
            RuntimeMethod::SessionCommandApply,
        ) => {
            requested_action(request) == Some("undo")
                && Undo::deserialize(&request.params)?
                    .rollback
                    .matches(selection)?
        }
        (RollbackCommand::ResumeRestore(revision), RuntimeMethod::SessionExchangeRecovery) => {
            requested_action(request) == Some("continue")
                && target
                    .preview_id
                    .is_none_or(|preview| preview == revision.preview_id)
        }
        (RollbackCommand::PrepareUndoRestore(revision), RuntimeMethod::SessionExchangeRecovery) => {
            requested_action(request) == Some("undo")
                && target
                    .preview_id
                    .is_none_or(|preview| preview == revision.preview_id)
        }
        _ => false,
    })
}

#[derive(serde::Serialize)]
#[serde(untagged)]
pub(super) enum OwnerReply {
    Preview(RestorePreview),
    Restored(RestoreResult),
}

/// Preserve preview pagination and restore completion fields expected by existing clients.
fn rollback_response(outcome: &RollbackOutcome) -> OwnerReply {
    match outcome {
        RollbackOutcome::Prepared {
            token,
            files,
            warnings,
        } => {
            let PreparedRollbackToken::Workspace { preview_id, .. } = token else {
                unreachable!("only workspace preparation returns a preview")
            };
            OwnerReply::Preview(RestorePreview::page(preview_id, *files, warnings, 0))
        }
        RollbackOutcome::Restored => OwnerReply::Restored(RestoreResult { restored: true }),
    }
}

/// Require nonempty transport identity or content at the adapter boundary.
fn text(value: Option<String>, field: &str) -> Result<String> {
    value
        .filter(|text| !text.trim().is_empty())
        .with_context(|| format!("owner command requires {field}"))
}
