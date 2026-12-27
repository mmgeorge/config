use {
  forge_rpc_macros::commands,
  crate::{Result, services::reply},
  forge_buffer::{
    edit::RegionEdit,
    identity::{DocumentId, RegionId, ViewId},
    input::DocumentInput,
    patch::{BufferPatch, BufferSnapshot},
    width::WidthProfile,
  },
  forge_github::{
    issue_store::IssueStore,
    model::GithubRepositoryId,
    remote::{
      ChoiceField, ConversationHead, GithubClient, IssueDetailRequest, ProjectChange,
      ProjectChangeResult, UploadedImage, projects::Projects,
    },
    service::{GithubService, ProjectEdit, ProjectEditMode, ProjectEditOutcome},
    sync::{SyncOutcome, SyncProgress, SyncRequest},
  },
  forge_github_view::issues::{
    document::IssueBrowserRequest,
    editor::{IssueDocumentService, IssueOpen, IssueReply, IssueSave, IssueUpdate},
  },
  forge_protocol::{
    RequestContext,
    contract::RequestEventName,
    message::{OutboundMessage, RequestEvent},
  },
  serde::{Deserialize, Serialize},
  std::{path::PathBuf, sync::Arc},
};

/// Reply to one operation of the issue document method.
#[derive(Serialize)]
#[serde(untagged)]
enum IssueDocumentResult {
  ConversationHead(ConversationHead),
  UploadedImage(UploadedImage),
  Projects(Projects),
  ProjectChange(ProjectChangeResult),
  Choices(Vec<String>),
  Open(IssueOpen),
  Snapshot(BufferSnapshot),
  Save(IssueSave),
  Reply(IssueReply),
  Refresh(IssueUpdate),
  View(Option<BufferPatch>),
  Browser(IssueBrowserRequest),
  Close(reply::Collected),
}

/// Request one issue document or related remote operation.
#[derive(Deserialize)]
#[serde(tag = "operation", rename_all = "snake_case", deny_unknown_fields)]
enum IssueRequest {
  ConversationHead {
    repository: GithubRepositoryId,
    number: u64,
  },
  UploadImage {
    repository: GithubRepositoryId,
    path: PathBuf,
    digest: String,
  },
  Projects {
    repository: GithubRepositoryId,
    number: u64,
  },
  ProjectChange {
    repository: GithubRepositoryId,
    change: ProjectChange,
    number: Option<u64>,
    baseline: Option<forge_github::remote::projects::FieldValue>,
    #[serde(default)]
    mode: ProjectEditMode,
  },
  Choices {
    repository: GithubRepositoryId,
    field: ChoiceField,
  },
  Open {
    document: DocumentId,
    database: PathBuf,
    repository: GithubRepositoryId,
    number: u64,
  },
  Preview {
    document: DocumentId,
    database: PathBuf,
    repository: GithubRepositoryId,
    number: u64,
    summary: Option<Box<forge_github::model::IssueDetail>>,
    width: WidthProfile,
  },
  Snapshot {
    document: DocumentId,
  },
  Save {
    document: DocumentId,
    region: Option<RegionId>,
    #[serde(default)]
    capture: Vec<RegionEdit>,
  },
  Reply {
    document: DocumentId,
    comment_id: Option<u64>,
    body: String,
    operation_id: String,
  },
  Refresh {
    document: DocumentId,
  },
  View {
    document: DocumentId,
    view: ViewId,
    width: WidthProfile,
  },
  CloseView {
    document: DocumentId,
    view: ViewId,
  },
  Act {
    input: DocumentInput,
  },
  Resolve {
    document: DocumentId,
    operation_id: String,
    resolution: forge_github::review_mutation::RecoveryResolution,
  },
  Close {
    document: DocumentId,
  },
}

/// Coordinate issue operations that span the document, cache and remote services.
pub(crate) struct Issues {
  /// GitHub storage and mutation queue.
  pub(crate) github: Arc<GithubService>,
  /// Shared GitHub HTTP client.
  pub(crate) remote: Arc<GithubClient>,
  /// Open issue documents.
  pub(crate) documents: Arc<IssueDocumentService>,
}

#[commands]
impl Issues {
  #[command("github.issue.document")]
  async fn document(&self, request: IssueRequest) -> Result<IssueDocumentResult> {
    let issues = &self.documents;
    let github = &self.github;
    let remote = &self.remote;
    let result = match request {
      IssueRequest::ConversationHead { repository, number } => {
        IssueDocumentResult::ConversationHead(remote.conversation_head(&repository, number).await?)
      },
      IssueRequest::UploadImage { repository, path, digest } => {
        IssueDocumentResult::UploadedImage(remote.upload_image(&repository, path, digest).await?)
      },
      IssueRequest::Projects { repository, number } => {
        IssueDocumentResult::Projects(github.projects(remote.clone(), repository, number).await?)
      },
      IssueRequest::ProjectChange { repository, number, baseline, mode, change } => {
        let edit = ProjectEdit { change, baseline, mode };
        IssueDocumentResult::ProjectChange(self.project_change(repository, number, edit).await?)
      },
      IssueRequest::Choices { repository, field } => {
        IssueDocumentResult::Choices(remote.header_choices(&repository, field).await?)
      },
      IssueRequest::Open { document, database, repository, number } => {
        let store = issue_store(database, &repository.repository_name())?;
        IssueDocumentResult::Open(
          issues.open(document, store, repository, number, remote.clone()).await?,
        )
      },
      IssueRequest::Preview { document, database, repository, number, summary, width } => {
        let store = issue_store(database, &repository.repository_name())?;
        let detail = IssueDetailRequest { repository, number };
        IssueDocumentResult::Snapshot(
          issues.preview(document, store, detail, summary.map(|item| *item), width).await?,
        )
      },
      IssueRequest::Snapshot { document } => {
        IssueDocumentResult::Open(issues.snapshot(&document).await?)
      },
      IssueRequest::Save { document, capture, region } => {
        IssueDocumentResult::Save(match region {
          Some(region) => issues.save_field(&document, region, capture).await?,
          None => issues.save(&document, capture).await?,
        })
      },
      IssueRequest::Reply { document, comment_id, body, operation_id } => {
        IssueDocumentResult::Reply(issues.comment(&document, comment_id, body, operation_id).await?)
      },
      IssueRequest::Refresh { document } => {
        IssueDocumentResult::Refresh(issues.refresh(&document).await?)
      },
      IssueRequest::View { document, view, width } => {
        IssueDocumentResult::View(issues.view(&document, view, width).await?)
      },
      IssueRequest::CloseView { document, view } => {
        IssueDocumentResult::View(issues.close_view(&document, &view).await?)
      },
      IssueRequest::Act { input } => IssueDocumentResult::Browser(issues.act(input).await?),
      IssueRequest::Resolve { document, operation_id, resolution } => {
        IssueDocumentResult::Save(issues.resolve(&document, operation_id, resolution).await?)
      },
      IssueRequest::Close { document } => IssueDocumentResult::Close(reply::Collected {
        collected: issues.close_collected(&document).await,
      }),
    };
    Ok(result)
  }

  #[command("github.issue.sync")]
  async fn sync(&self, params: IssueSyncRequest, context: &RequestContext) -> Result<SyncOutcome> {
    let store = issue_store(params.database, &params.request.repository.repository_name())?;
    let remote = self.remote.clone();
    let (sender, mut progress) = tokio::sync::watch::channel(SyncProgress::default());
    let mut observing = params.progress;
    let sync = self.github.sync(remote, store, params.request, observing.then_some(sender));
    tokio::pin!(sync);
    loop {
      tokio::select! {
        biased;
        result = &mut sync => return Ok(result?),
        changed = progress.changed(), if observing => {
          if changed.is_err() {
            observing = false;
            continue;
          }
          let update = progress.borrow_and_update().clone();
          context.sender().send_progress(OutboundMessage::RequestEvent(RequestEvent::new(
            context.id(),
            RequestEventName::GithubIssueSyncProgress,
            update,
          )?))?;
        }
      }
    }
  }

  async fn project_change(
    &self,
    repository: GithubRepositoryId,
    number: Option<u64>,
    edit: ProjectEdit,
  ) -> Result<ProjectChangeResult> {
    let mode = edit.mode;
    match self.github.project_edit(self.remote.clone(), repository, number, edit).await {
      Ok(ProjectEditOutcome::Applied { item_id }) => Ok(ProjectChangeResult { item_id }),
      Ok(ProjectEditOutcome::Unchanged) => Err(crate::HostError::Rpc {
        code: "project_change_unchanged",
        message: "Original project state still present".into(),
      }),
      Ok(ProjectEditOutcome::Conflict) => Err(crate::HostError::Rpc {
        code: "project_change_conflict",
        message: "GitHub project state changed".into(),
      }),
      Err(error) if mode == ProjectEditMode::Apply && error.is_not_started() => {
        Err(crate::HostError::Rpc {
          code: "project_change_not_started",
          message: error.to_string(),
        })
      },
      Err(error) => Err(error.into()),
    }
  }
}

/// Remote synchronization request and its local destination.
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct IssueSyncRequest {
  database: PathBuf,
  request: SyncRequest,
  #[serde(default)]
  progress: bool,
}

/// Construct the editor's issue cache with the same lock deadline for previews
/// and synchronization.
fn issue_store(database: PathBuf, repository: &str) -> Result<IssueStore> {
  Ok(IssueStore::new(database, repository, IssueStore::DEFAULT_LOCK_TIMEOUT)?)
}
