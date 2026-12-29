//! Decode checkpoint requests and queue rollback commands.
use {
  super::*,
  crate::{
    protocol::rollback::{ApplyRollback, PrepareRollback, RestorePreview, RestoreResult},
    session::{
      command::{Command, CommandId, CommandOutcome, CommandRequest},
      rollback::{PreparedRollbackToken, RollbackCommand, RollbackOutcome, RollbackSelection},
    },
  },
  serde::Deserialize,
  forge_protocol::CommandOutput,
};

pub(super) struct RollbackRequest {
  id: CommandId,
  target: RollbackAction,
}

enum RollbackAction {
  Prepare(PrepareRollback),
  Workspace(String),
  Conversation(PreparedRollbackToken),
  Recover { preview_id: Option<String>, undo: bool },
}

impl RollbackRequest {
  /// Decode the requested preview, thread or recovery target.
  pub(super) fn decode(method: RuntimeMethod, request: &Request) -> Result<Self> {
    let id = rollback_command_id(request)?;
    let target = match method {
      RuntimeMethod::SessionExchangeRollbackPrepare => {
        let input = PrepareRollback::deserialize(&request.params)?;
        ensure!(!input.exchange_id.trim().is_empty(), "rollback command requires exchange_id");
        RollbackAction::Prepare(input)
      },
      RuntimeMethod::SessionExchangeRollbackApply => {
        let target = RollbackTarget::deserialize(&request.params)?;
        ensure!(
          matches!(target.scope.as_deref(), None | Some("workspace" | "conversation")),
          "unknown rollback scope"
        );
        if target.scope.as_deref() == Some("conversation") {
          RollbackAction::Conversation(target.thread_token()?)
        }
        else {
          let input = ApplyRollback::deserialize(&request.params)?;
          ensure!(!input.preview_id.trim().is_empty(), "rollback command requires preview_id");
          RollbackAction::Workspace(input.preview_id)
        }
      },
      _ => unreachable!("only rollback commands use this decoder"),
    };
    Ok(Self { id, target })
  }

  /// Decode recovery parameters after selecting continue or undo.
  pub(super) fn recover(request: &Request, undo: bool) -> Result<Self> {
    let id = rollback_command_id(request)?;
    let preview_id = RollbackTarget::deserialize(&request.params)?.preview_id;
    Ok(Self { id, target: RollbackAction::Recover { preview_id, undo } })
  }
}

/// Queue a rollback command and reply with its result.
pub(super) async fn apply(
  handle: &SessionHandle,
  RollbackRequest { id, target }: RollbackRequest,
  sender: &outbound::Sender,
  turn: crate::session::RequestTurn,
) -> Result<CommandOutput> {
  let selected = capture_rollback(handle, target).await?;
  let command = Command::Rollback(crate::session::rollback_job::capture_rollback(
    &*handle.context.live.lock().await,
    &selected,
  )?);
  match handle.execute_command(CommandRequest { id, command }, sender, turn).await {
    Ok(result) => {
      let CommandOutcome::Rollback(outcome) = &result.outcome
      else {
        crate::error::bail!("session returned an outcome for a different command")
      };
      Ok(CommandOutput::encode(rollback_response(outcome))?)
    },
    Err(error) => Ok(CommandOutput::failure(error.code(), error.to_string())),
  }
}

fn rollback_command_id(request: &Request) -> Result<CommandId> {
  Ok(CommandId::new(
    OperationIdentity::deserialize(&request.params)?
      .operation_id
      .unwrap_or_else(|| uuid::Uuid::new_v4().to_string()),
  )?)
}

async fn capture_rollback(handle: &SessionHandle, target: RollbackAction) -> Result<RollbackCommand> {
  match target {
    RollbackAction::Prepare(input) => {
      let latest = match input.latest_exchange_id {
        Some(latest) => latest,
        None => handle.context.view.latest_rollback_exchange_id()?,
      };
      Ok(RollbackCommand::Prepare(RollbackSelection::new(input.exchange_id, latest)))
    },
    RollbackAction::Workspace(preview_id) => {
      let token = crate::session::rollback_job::rollback_token(&*handle.context.live.lock().await, &preview_id)?;
      Ok(RollbackCommand::Apply(token))
    },
    RollbackAction::Conversation(token) => Ok(RollbackCommand::Apply(token)),
    RollbackAction::Recover { preview_id, undo } => {
      let revision = crate::session::rollback_job::restore_revision(&*handle.context.live.lock().await)?;
      if let Some(expected) = preview_id {
        ensure!(expected == revision.preview_id, "restore journal changed");
      }
      if undo {
        return Ok(RollbackCommand::PrepareUndoRestore(revision));
      }
      Ok(RollbackCommand::ResumeRestore(revision))
    },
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
enum RollbackReply {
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
      let PreparedRollbackToken::Workspace { preview_id, .. } = token
      else {
        unreachable!("only workspace preparation returns a preview")
      };
      RollbackReply::Preview(RestorePreview::page(preview_id, *files, warnings, 0))
    },
    RollbackOutcome::Restored => RollbackReply::Restored(RestoreResult { restored: true }),
  }
}

/// Require nonempty transport identity or content at the adapter boundary.
fn text(value: Option<String>, field: &str) -> Result<String> {
  value
    .filter(|text| !text.trim().is_empty())
    .with_context(|| format!("rollback command requires {field}"))
}
