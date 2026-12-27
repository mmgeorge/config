use {
  forge_git::writer::{GitWriteAction, WriteOutcome, WriteTargetState},
  serde::{Deserialize, Serialize},
  std::path::PathBuf,
};

#[derive(Deserialize, Serialize)]
#[serde(tag = "operation", rename_all = "snake_case", deny_unknown_fields)]
pub enum WriteRequest {
  /// Run one Git write and stream its output until it settles.
  Run {
    workspace: PathBuf,
    action: WriteAction,
  },
  /// Cancel the write named by its progress events.
  Cancel { operation_id: u64 },
}

#[derive(Deserialize, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case", deny_unknown_fields)]
pub enum WriteAction {
  CreateBranch {
    name: String,
  },
  CommitEditor {
    command: String,
    #[serde(default)]
    amend: bool,
  },
  Push,
  PublishBranch {
    name: String,
    head: Option<String>,
  },
  Pull,
}

impl forge_protocol::HostRequest for WriteRequest {
  fn method(&self) -> &'static str {
    "repository.write"
  }
}

impl WriteAction {
  pub(crate) fn into_action(self) -> GitWriteAction {
    match self {
      Self::CreateBranch { name } => GitWriteAction::CreateBranch { name },
      Self::CommitEditor { command, amend } => GitWriteAction::CommitWithEditor { command, amend },
      Self::Push => GitWriteAction::Push,
      Self::PublishBranch { name, head } => GitWriteAction::PublishBranch {
        name,
        expected_head: head,
      },
      Self::Pull => GitWriteAction::Pull,
    }
  }
}

#[derive(Serialize)]
pub(crate) struct WriteReceipt<'a> {
  operation_id: u64,
  success: bool,
  target: Vec<TargetReceipt<'a>>,
  pub(crate) settlement_diagnostic: Option<String>,
}

#[derive(Serialize)]
struct TargetReceipt<'a> {
  #[serde(rename = "completion")]
  state: &'static str,
  diagnostic: Option<&'a str>,
  exit_code: Option<i32>,
}

/// Describe each target's write result for the editor.
pub(crate) fn receipt(outcome: &WriteOutcome) -> WriteReceipt<'_> {
  let target = outcome
    .target
    .iter()
    .map(|target| TargetReceipt {
      state: match target.state {
        WriteTargetState::Completed => "completed",
        WriteTargetState::Rejected => "rejected",
        WriteTargetState::OutcomeUnknown => "outcome_unknown",
        WriteTargetState::NotStarted => "not_started",
      },
      diagnostic: target.diagnostic.as_deref(),
      exit_code: target.exit_code,
    })
    .collect();
  WriteReceipt {
    operation_id: outcome.operation.value(),
    success: outcome
      .target
      .iter()
      .all(|target| target.state == WriteTargetState::Completed),
    target,
    settlement_diagnostic: outcome.settlement_diagnostic.clone(),
  }
}
