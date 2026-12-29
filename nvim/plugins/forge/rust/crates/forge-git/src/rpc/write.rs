use {
  base64::{Engine, engine::general_purpose::STANDARD},
  crate::{
    command::{CommandProgress, CommandStream},
    error::Result,
    writer::{GitWriteAction, WriteOutcome, WriteTargetState},
  },
  forge_protocol::{
    RpcRequest, contract::RequestEventName, message::RequestEvent, outbound,
  },
  serde::{Deserialize, Serialize},
  std::{path::PathBuf, time::Duration},
};

/// Run or cancel an editor Git write.
#[derive(Deserialize, Serialize)]
#[serde(tag = "operation", rename_all = "snake_case", deny_unknown_fields)]
pub enum WriteRequest {
  /// Run a write and stream its output until settlement.
  Run {
    workspace: PathBuf,
    action: WriteAction,
  },
  /// Request cancellation of the operation named by its progress events.
  Cancel { operation_id: u64 },
}

impl RpcRequest for WriteRequest {
  const METHOD: &'static str = "repository.write";
  type Response = WriteResult;
}

/// Git writes available directly to the editor.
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

impl From<WriteAction> for GitWriteAction {
  fn from(action: WriteAction) -> Self {
    match action {
      WriteAction::CreateBranch { name } => Self::CreateBranch { name },
      WriteAction::CommitEditor { command, amend } => Self::CommitWithEditor { command, amend },
      WriteAction::Push => Self::Push,
      WriteAction::PublishBranch { name, head } => Self::PublishBranch {
        name,
        expected_head: head,
      },
      WriteAction::Pull => Self::Pull,
    }
  }
}

/// Reply to a write or acknowledgement of a cancellation request.
#[derive(Debug, Deserialize, Serialize)]
#[serde(untagged)]
pub enum WriteResult {
  Completed(WriteReceipt),
  Cancelled { cancellation_requested: bool },
}

/// Settled Git write and its per-target outcomes.
#[derive(Debug, Deserialize, Serialize)]
pub struct WriteReceipt {
  /// Operation identity shared with progress and cancellation.
  pub operation_id: u64,
  /// Whether every target completed.
  pub success: bool,
  /// Outcome for each target.
  pub target: Vec<TargetReceipt>,
  /// Failure encountered while collecting the resulting state.
  pub settlement_diagnostic: Option<String>,
}

/// Completion state and process diagnostic for one write target.
#[derive(Debug, Deserialize, Serialize)]
pub struct TargetReceipt {
  /// Whether Git completed the write, rejected it, or left it uncertain.
  pub completion: WriteTargetState,
  /// Failure details, when available.
  pub diagnostic: Option<String>,
  /// Git's exit code, when available.
  pub exit_code: Option<i32>,
}

/// Unstructured Git process output sent in request progress.
#[derive(Debug, Deserialize, Serialize)]
pub struct WriteProgress {
  /// Operation identity used to request cancellation.
  pub operation_id: u64,
  /// Process stream that produced the bytes.
  pub stream: WriteStream,
  /// Sequence of the output chunk.
  pub sequence: u64,
  /// Base64-encoded output.
  pub bytes: String,
}

/// Process streams captured for a Git write.
#[derive(Clone, Copy, Debug, Deserialize, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum WriteStream {
  Stdout,
  Stderr,
}

/// Describe each target's write result for the editor.
pub fn receipt(outcome: &WriteOutcome) -> WriteReceipt {
  let target = outcome
    .target
    .iter()
    .map(|target| TargetReceipt {
      completion: target.state,
      diagnostic: target.diagnostic.clone(),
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

/// Send one output chunk within the write's progress delivery deadline.
pub(crate) async fn send_progress(
  sink: &outbound::Sender,
  request_id: u64,
  operation_id: u64,
  progress: CommandProgress,
) -> Result<()> {
  let stream = match progress.stream {
    CommandStream::Stdout => WriteStream::Stdout,
    CommandStream::Stderr => WriteStream::Stderr,
  };
  let message = RequestEvent::new(
    request_id,
    RequestEventName::RepositoryWriteProgress,
    WriteProgress {
      operation_id,
      stream,
      sequence: progress.sequence,
      bytes: STANDARD.encode(progress.bytes),
    },
  )?;
  tokio::time::timeout(Duration::from_secs(2), sink.send(message))
    .await
    .map_err(|error| {
      crate::GitError::external("Sending Git progress exceeded its bounded wait", error)
    })??;
  Ok(())
}
