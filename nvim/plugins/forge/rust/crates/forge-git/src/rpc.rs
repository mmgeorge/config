//! Editor commands and wire types for the repository store.

/// Editor-allowed Git writes and their progress and receipts.
pub mod write;

use {
  base64::{Engine, engine::general_purpose::STANDARD},
  crate::{
    command::CommandProgressSink,
    error::{Context, Result, ensure},
    mutation::OperationId,
    store::RepositoryStore,
    writer::GitWriteAction,
  },
  forge_protocol::{RequestContext, RpcRequest},
  forge_rpc_macros::commands,
  serde::{Deserialize, Serialize},
  std::{path::PathBuf, sync::Arc},
  write::{WriteRequest, WriteResult, receipt, send_progress},
};

const PAGE_BYTES: usize = 128 * 1024;

/// Set the cache used for locating the system Git configuration.
#[derive(Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct InitializeGit {
  /// Absolute cache file path.
  pub cache_path: PathBuf,
}

impl RpcRequest for InitializeGit {
  type Response = CacheStatus;

  const METHOD: &'static str = "git.initialize";
}

/// Cache configuration outcome, including a diagnostic if setup failed.
#[derive(Debug, Serialize, Deserialize)]
pub struct CacheStatus {
  state: String,
  #[serde(skip_serializing_if = "Option::is_none")]
  warning: Option<String>,
}

impl From<Result<&'static str>> for CacheStatus {
  fn from(configured: Result<&'static str>) -> Self {
    match configured {
      Ok(state) => Self { state: state.into(), warning: None },
      Err(error) => Self {
        state: "error".into(),
        warning: Some(format!("Git configuration location cache: {error:#}")),
      },
    }
  }
}

/// Request the first page or continue the same repository revision snapshot.
#[derive(Default, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct RevisionRequest {
  /// Path used to resolve the repository.
  pub workspace: PathBuf,
  /// Snapshot revision from the preceding page.
  pub revision: Option<u64>,
  /// Repository identity from the preceding page.
  pub repository: Option<String>,
  /// Source identity from the preceding page.
  pub reference_digest: Option<String>,
  /// Byte offset in the encoded snapshot before Base64.
  #[serde(default)]
  pub offset: usize,
}

impl RpcRequest for RevisionRequest {
  type Response = RevisionPage;

  const METHOD: &'static str = "repository.revision.list";
}

/// One page of a repository revision snapshot.
#[derive(Debug, Serialize, Deserialize)]
pub struct RevisionPage {
  revision: u64,
  repository: String,
  reference_digest: String,
  offset: usize,
  next_offset: usize,
  total_bytes: usize,
  count: usize,
  data: String,
}

#[commands]
impl RepositoryStore {
  #[command("repository.write")]
  async fn write(
    self: &Arc<Self>,
    params: WriteRequest,
    context: &RequestContext,
  ) -> Result<WriteResult> {
    match params {
      WriteRequest::Run { workspace, action } => {
        self.run_write(workspace, action.into(), context).await
      },
      WriteRequest::Cancel { operation_id } => {
        self.writes.cancel(OperationId::from_value(operation_id)?);
        Ok(WriteResult::Cancelled { cancellation_requested: true })
      },
    }
  }

  async fn run_write(
    self: &Arc<Self>,
    workspace: PathBuf,
    action: GitWriteAction,
    context: &RequestContext,
  ) -> Result<WriteResult> {
    let repository = self
      .open(workspace)
      .await?
      .context("workspace is not a Git repository")?;
    let mut intent = self.reserve_with_preconditions(repository, action).await?;
    let operation_id = intent.operation().value();
    let request_id = context.id();
    let sink = context.sender().clone();
    intent.set_progress(CommandProgressSink::new(move |progress| {
      let sink = sink.clone();
      async move { send_progress(&sink, request_id, operation_id, progress).await }
    }));
    let outcome = intent.submit()?.finish().await?;
    Ok(WriteResult::Completed(receipt(&outcome)))
  }

  #[command("git.initialize")]
  async fn initialize(&self, InitializeGit { cache_path }: InitializeGit) -> Result<CacheStatus> {
    ensure!(cache_path.is_absolute(), "Git configuration cache must be an absolute path");
    let cache = match self
      .reads
      .submit(move |_| crate::config_location::configure(&cache_path))
    {
      Ok(job) => job.finish().await,
      Err(error) => Err(error.into()),
    };
    Ok(CacheStatus::from(cache))
  }

  #[command("repository.revision.list")]
  async fn revisions(&self, params: RevisionRequest) -> Result<RevisionPage> {
    let repository = self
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
        let branches = repository.branches().context("branch list was invalidated")?;
        ensure!(branches.id.0 == id, "branch list was superseded");
        ensure!(
          params.repository.as_ref() == Some(&identity),
          "revision page repository identity changed"
        );
        branches
      },
      None => {
        ensure!(params.offset == 0, "initial revision request requires zero offset");
        repository.refresh_branches(self).await?
      },
    };
    // Encode the list revision as a fixed-width source identifier.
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
}
