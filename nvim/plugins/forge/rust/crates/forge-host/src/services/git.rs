use {
  forge_rpc_macros::commands,
  crate::{
    error::{Context, Result},
    rpc::git::{WriteReceipt, WriteRequest, receipt},
  },
  base64::{Engine, engine::general_purpose::STANDARD},
  forge_git::{
    command::{CommandProgress, CommandStream},
    mutation::OperationId,
    store::RepositoryStore,
    writer::{GitWriteAction, GitWriteService},
  },
  forge_protocol::{
    RequestContext,
    contract::RequestEventName,
    message::{OutboundMessage, RequestEvent},
    outbound::MessageSender,
  },
  serde::Serialize,
  std::{path::PathBuf, sync::Arc, time::Duration},
};

/// Reply to a write or a cancellation for that write.
#[derive(Serialize)]
#[serde(untagged)]
pub(crate) enum WriteResult {
  Completed(WriteReceipt),
  Cancelled { cancellation_requested: bool },
}

/// Coordinate repository lookup and write execution for the editor.
pub(crate) struct GitHost {
  /// Repository lookup and write cancellation.
  pub(crate) repositories: Arc<RepositoryStore>,
  /// Write execution and settlement.
  pub(crate) writer: Arc<GitWriteService>,
}

#[commands]
impl GitHost {
  #[command("repository.write")]
  async fn write(&self, params: WriteRequest, context: &RequestContext) -> Result<WriteResult> {
    match params {
      WriteRequest::Run { workspace, action } => {
        self.run_write(workspace, action.into_action(), context).await
      },
      WriteRequest::Cancel { operation_id } => {
        self.repositories.writes.cancel(OperationId::from_value(operation_id)?);
        Ok(WriteResult::Cancelled { cancellation_requested: true })
      },
    }
  }

  async fn run_write(
    &self,
    workspace: PathBuf,
    action: GitWriteAction,
    context: &RequestContext,
  ) -> Result<WriteResult> {
    let repository = self
      .repositories
      .open(workspace)
      .await?
      .context("workspace is not a Git repository")?;
    let mut intent = self
      .writer
      .reserve_with_preconditions(repository, action)
      .await?;
    let operation_id = intent.operation().value();
    let request_id = context.id();
    let sink = context.sender().clone();
    let runtime = tokio::runtime::Handle::current();
    intent.set_progress(Arc::new(move |progress| {
      runtime.block_on(send_progress(&sink, request_id, operation_id, progress))
    }));
    let outcome = self.writer.submit(intent)?.finish().await?;
    Ok(WriteResult::Completed(receipt(&outcome)))
  }
}

#[derive(Serialize)]
struct Progress {
  operation_id: u64,
  stream: &'static str,
  sequence: u64,
  bytes: String,
}

async fn send_progress(
  sink: &MessageSender,
  request_id: u64,
  operation_id: u64,
  progress: CommandProgress,
) -> forge_git::error::Result<()> {
  let stream = match progress.stream {
    CommandStream::Stdout => "stdout",
    CommandStream::Stderr => "stderr",
  };
  let message = OutboundMessage::RequestEvent(RequestEvent::new(
    request_id,
    RequestEventName::RepositoryWriteProgress,
    Progress {
      operation_id,
      stream,
      sequence: progress.sequence,
      bytes: STANDARD.encode(progress.bytes),
    },
  )?);
  tokio::time::timeout(Duration::from_secs(2), sink.send_wait(message))
    .await
    .map_err(|error| {
      forge_git::GitError::external("Sending Git progress exceeded its bounded wait", error)
    })??;
  Ok(())
}
