use {
  super::reply,
  crate::{
    error::{Context, Result, ensure},
    rpc::{RevisionPage, RevisionRequest, git::{WriteRequest, receipt}},
  },
  base64::{Engine, engine::general_purpose::STANDARD},
  forge_git::{
    command::{CommandProgress, CommandStream},
    mutation::OperationId,
    store::RepositoryStore,
  },
  forge_protocol::{message::{Message, Request, RequestEvent}, outbound::MessageSender},
  serde::Serialize,
  std::{sync::Arc, time::Duration},
};

pub(crate) enum Route {
  RepositoryWrite,
  RepositoryRevisionList,
}

/// Execute a repository request and encode its result.
pub(super) async fn route(
  operation: Route,
  repositories: &Arc<RepositoryStore>,
  writer: &forge_git::writer::GitWriteService,
  mut request: Request,
  sink: &MessageSender,
) -> Result<reply::Payload> {
  match operation {
    Route::RepositoryWrite => {
      let params = request.take_params()?;
      write(repositories, writer, params, request.id, sink).await
    },
    Route::RepositoryRevisionList => {
      let page = revision_page(repositories, request.take_params()?).await?;
      reply::encode(page)
    },
  }
}

#[derive(Serialize)]
struct Progress {
  operation_id: u64,
  stream: &'static str,
  sequence: u64,
  bytes: String,
}

#[derive(Serialize)]
struct Cancellation {
  cancellation_requested: bool,
}

/// Execute or cancel a Git write and encode its result.
async fn write(
  repositories: &forge_git::store::RepositoryStore,
  writer: &forge_git::writer::GitWriteService,
  request: WriteRequest,
  request_id: u64,
  sink: &MessageSender,
) -> Result<reply::Payload> {
  match request {
    WriteRequest::Run { workspace, action } => {
      let repository = repositories
        .open(workspace)
        .await?
        .context("workspace is not a Git repository")?;
      let mut intent = writer
        .reserve_with_preconditions(repository, action.into_action())
        .await?;
      let operation_id = intent.operation().value();
      let sink = sink.clone();
      let runtime = tokio::runtime::Handle::current();
      intent.set_progress(Arc::new(move |progress: CommandProgress| {
        let stream = match progress.stream {
          CommandStream::Stdout => "stdout",
          CommandStream::Stderr => "stderr",
        };
        let message = Message::RequestEvent(RequestEvent::new(
          request_id,
          forge_protocol::contract::RequestEventName::RepositoryWriteProgress,
          Progress {
            operation_id,
            stream,
            sequence: progress.sequence,
            bytes: STANDARD.encode(progress.bytes),
          },
        )?);
        runtime.block_on(async {
          tokio::time::timeout(Duration::from_secs(2), sink.send_wait(message))
            .await
            .map_err(|error| {
              forge_git::GitError::external("Sending Git progress exceeded its bounded wait", error)
            })??;
          Ok(())
        })
      }));
      let outcome = writer.submit(intent)?.finish().await?;
      reply::encode(receipt(&outcome))
    },
    WriteRequest::Cancel { operation_id } => {
      repositories
        .writes
        .cancel(OperationId::from_value(operation_id)?);
      reply::encode(Cancellation {
        cancellation_requested: true,
      })
    },
  }
}

const PAGE_BYTES: usize = 128 * 1024;

async fn revision_page(
  repositories: &Arc<RepositoryStore>,
  params: RevisionRequest,
) -> Result<RevisionPage> {
  let repository = repositories
    .open(params.workspace)
    .await?
    .context("revision lookup requires a Git repository")?;
  let identity = STANDARD.encode(
    repository
      .identity
      .git_directory
      .as_os_str()
      .as_encoded_bytes(),
  );
  let branches = match params.revision {
    Some(id) => {
      let branches = repository
        .branches()
        .context("branch list was invalidated")?;
      ensure!(branches.id.0 == id, "branch list was superseded");
      ensure!(
        params.repository.as_ref() == Some(&identity),
        "revision page repository identity changed"
      );
      branches
    },
    None => {
      ensure!(params.offset == 0, "initial revision request requires zero offset");
      repository.refresh_branches(repositories).await?
    },
  };
  // The paging protocol encodes the list revision as a fixed-width source
  // identifier.
  let revision = branches.id.0;
  let reference_digest = format!("{revision:064x}");
  if params.revision.is_some() {
    ensure!(
      params.reference_digest.as_ref() == Some(&reference_digest),
      "revision page source identity changed"
    );
  }
  let offset = params.offset;
  let (payload, total_bytes) = branches.page(&repository, offset, PAGE_BYTES)?;
  Ok(RevisionPage {
    revision,
    repository: identity,
    reference_digest,
    offset,
    next_offset: offset + payload.len(),
    total_bytes,
    count: branches.count,
    data: STANDARD.encode(payload),
  })
}
