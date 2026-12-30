//! Decode checkpoint requests and queue rollback commands.
use {
  super::*,
  crate::{
    history::{HistoryStore, ReadStore},
    protocol::rollback::{ApplyRollback, PrepareRollback, RestorePreview, RestoreResult},
    session::{
      command::{Command, CommandId, CommandOutcome, CommandRequest},
      rollback::{PreparedRollbackToken, RollbackCommand, RollbackOutcome, RollbackSelection},
      rollback_job::{capture_selection, restore_revision, rollback_token},
    },
  },
  forge_protocol::CommandOutput,
  serde::Deserialize,
};

pub(super) struct RollbackRequest {
  id: CommandId,
  target: RollbackAction,
}

enum RollbackAction {
  Prepare(PrepareRollback),
  Workspace(String),
  Conversation(RollbackSelection),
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
          RollbackAction::Conversation(target.thread_selection()?)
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
  handle: &Session,
  RollbackRequest { id, target }: RollbackRequest,
  sender: &outbound::Sender,
  turn: crate::session::RequestTurn,
) -> Result<CommandOutput> {
  let data_root = handle.state.data_root.clone();
  let session_id = handle.state.session_id().to_owned();
  let selected = tokio::task::spawn_blocking(move || {
    let store = ReadStore::current(&data_root)?;
    capture_rollback(&store, &session_id, target)
  })
  .await??;
  let command = Command::Rollback(selected);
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

fn capture_rollback(store: &HistoryStore, session_id: &str, target: RollbackAction) -> Result<RollbackCommand> {
  match target {
    RollbackAction::Prepare(input) => store.read_snapshot(|| {
      let latest = match input.latest_exchange_id {
        Some(latest) => latest,
        None => {
          store
            .load_session(session_id)?
            .context("session context does not exist")?;
          store
            .latest_exchange_id(session_id)?
            .context("exchange history is empty")?
        },
      };
      let selection = RollbackSelection::new(input.exchange_id, latest);
      Ok(RollbackCommand::Prepare(capture_selection(
        store, session_id, selection,
      )?))
    }),
    RollbackAction::Workspace(preview_id) => {
      let token = rollback_token(&store.objects, session_id, &preview_id)?;
      Ok(RollbackCommand::Apply(token))
    },
    RollbackAction::Conversation(selection) => {
      let selection = capture_selection(store, session_id, selection)?;
      Ok(RollbackCommand::Apply(PreparedRollbackToken::Thread { selection }))
    },
    RollbackAction::Recover { preview_id, undo } => {
      let revision = restore_revision(&store.objects, session_id)?;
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
  fn thread_selection(self) -> Result<RollbackSelection> {
    ensure!(
      self.scope.as_deref() == Some("conversation"),
      "undo requires conversation rollback scope"
    );
    Ok(RollbackSelection::new(
      text(self.exchange_id, "exchange_id")?,
      text(self.latest_exchange_id, "latest_exchange_id")?,
    ))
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
