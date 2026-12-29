use {
  crate::{
    error::{Context, GithubViewError, Result, ensure},
    issues::document::{IssueBrowserRequest, IssueDocument, IssueFieldState, refresh, view},
    jobs::JobOwner,
  },
  forge_buffer::{
    admission::{DocumentAdmission, DocumentAdmissionStore},
    edit::{EditBudget, RegionEdit, SaveOutcome},
    identity::{DocumentId, RegionId, ViewId},
    input::DocumentInput,
    patch::{BufferPatch, BufferSnapshot},
    width::WidthProfile,
  },
  forge_github::{
    error::GithubError,
    issue_store::IssueStore,
    model::GithubRepositoryId,
    recovery::{
      RecoveryOperation, RecoveryPhase, RecoveryRecord, RecoveryResource, RecoveryResourceKind,
    },
    remote::{
      ChoiceField, ConversationHead, GithubClient, GithubRemote, IssueDetailRequest, ProjectChange,
      ProjectChangeResult, UploadedImage, projects::Projects,
    },
    review_mutation::{ReviewMutation, ReviewMutationRequest},
    service::{GithubService, ProjectEdit, ProjectEditMode, ProjectEditOutcome},
    sync::{SyncOutcome, SyncProgress, SyncRequest},
  },
  forge_protocol::{RequestContext, contract::RequestEventName, message::RequestEvent},
  forge_rpc_macros::commands,
  serde::{Deserialize, Serialize},
  std::{
    collections::{HashMap, HashSet},
    future::Future,
    path::PathBuf,
    sync::{
      Arc, Mutex, Weak,
      atomic::{AtomicBool, Ordering},
    },
  },
  tokio::sync::oneshot,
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
  Close { collected: bool },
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

/// Remote synchronization request and its local destination.
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct IssueSyncRequest {
  database: PathBuf,
  request: SyncRequest,
  #[serde(default)]
  progress: bool,
}

/// Own issue documents and their work through a shared GitHub remote.
#[derive(Clone)]
pub struct IssueDocumentService<R = Arc<GithubClient>> {
  github: GithubService,
  remote: R,
  analysis: Arc<forge_syntax::workers::AnalysisPool>,
  budget: EditBudget,
  admission: Arc<DocumentAdmissionStore>,
  state: Arc<Mutex<IssueServiceState>>,
  jobs: Arc<JobOwner>,
}
#[derive(Default)]
struct IssueServiceState {
  closed: bool,
  document: HashMap<DocumentId, Arc<IssueOwner>>,
  resource: HashSet<(GithubRepositoryId, u64)>,
}
struct IssueOwner {
  admission: Arc<DocumentAdmission>,
  document: tokio::sync::Mutex<IssueDocument>,
  resource: RecoveryResource,
  store: IssueStore,
  recovery: Mutex<Option<RecoveryRecord>>,
  saving: AtomicBool,
  layout: tokio::sync::Mutex<()>,
  _lease: IssueResourceLease,
}
struct IssueResourceLease {
  state: Weak<Mutex<IssueServiceState>>,
  key: (GithubRepositoryId, u64),
}
impl Drop for IssueResourceLease {
  fn drop(&mut self) {
    if let Some(state) = self.state.upgrade() {
      state
        .lock()
        .expect("issue registry")
        .resource
        .remove(&self.key);
    }
  }
}
struct IssueSaveGuard(Arc<IssueOwner>);
impl IssueSaveGuard {
  fn acquire(owner: &Arc<IssueOwner>) -> Result<Self> {
    owner.admission.check()?;
    ensure!(
      owner
        .saving
        .compare_exchange(false, true, Ordering::AcqRel, Ordering::Acquire)
        .is_ok(),
      "issue remote operation is already active"
    );
    Ok(Self(owner.clone()))
  }
}
impl Drop for IssueSaveGuard {
  fn drop(&mut self) {
    self.0.saving.store(false, Ordering::Release);
  }
}
#[derive(Serialize)]
pub struct IssueOpen {
  pub(crate) refresh_on_open: bool,
  pub(crate) fresh_required: bool,
  pub snapshot: BufferSnapshot,
  pub fields: Vec<IssueFieldState>,
  pub recovery: Option<RecoveryRecord>,
}
#[derive(Serialize)]
pub struct IssueSave {
  pub fresh_required: bool,
  pub fields: Vec<IssueFieldState>,
  pub recovery: Option<RecoveryRecord>,
  pub(crate) diagnostic: Option<String>,
}

/// A reply settles independently of the editable issue fields.
#[derive(Serialize)]
pub struct IssueReply {
  #[serde(serialize_with = "serialize_outcome")]
  pub outcome: SaveOutcome,
  pub(crate) recovery: Option<RecoveryRecord>,
  pub diagnostic: Option<String>,
}

impl IssueReply {
  fn rejected(reason: &str) -> Self {
    Self {
      outcome: SaveOutcome::Rejected,
      diagnostic: Some(reason.to_owned()),
      recovery: None,
    }
  }
}

fn serialize_outcome<S: serde::Serializer>(
  outcome: &SaveOutcome,
  serializer: S,
) -> Result<S::Ok, S::Error> {
  serializer.serialize_str(match outcome {
    SaveOutcome::Confirmed => "confirmed",
    SaveOutcome::Rejected => "rejected",
    SaveOutcome::Uncertain => "uncertain",
  })
}

#[derive(Serialize)]
pub struct IssueUpdate {
  pub(crate) patch: Option<forge_buffer::patch::BufferPatch>,
  pub(crate) fields: Vec<IssueFieldState>,
  pub(crate) recovery: Option<RecoveryRecord>,
  pub(crate) fresh_required: bool,
}

impl<T: GithubRemote + 'static> IssueDocumentService<Arc<T>> {
  /// Create an issue document service bound to shared storage and a remote.
  pub fn new(
    github: GithubService,
    remote: Arc<T>,
    budget: EditBudget,
    analysis: Arc<forge_syntax::workers::AnalysisPool>,
  ) -> Self {
    Self {
      github,
      remote,
      analysis,
      budget,
      admission: Arc::default(),
      state: Arc::default(),
      jobs: Arc::new(JobOwner::new("issue")),
    }
  }

  pub async fn open(
    &self,
    id: DocumentId,
    store: IssueStore,
    repository: GithubRepositoryId,
    number: u64,
  ) -> Result<IssueOpen> {
    ensure!(number > 0 && number <= i32::MAX as u64, "invalid issue number");
    let admission = Arc::new(self.admission.admit(id.clone())?);
    let key = (repository.clone(), number);
    {
      let mut state = self.state.lock().expect("issue registry");
      ensure!(!state.closed, "issue service is closed");
      ensure!(state.resource.insert(key.clone()), "issue already has an open document");
    }
    let lease = IssueResourceLease {
      state: Arc::downgrade(&self.state),
      key,
    };
    let service = self.clone();
    let (sender, receiver) = oneshot::channel();
    self.jobs.spawn(async move {
      let result = async {
        let cached = service.github.cached_detail(store.clone(), number).await?;
        let refresh_on_open = cached.is_some();
        let detail = match cached {
          Some(detail) => detail,
          None => {
            service
              .github
              .fetch_detail(service.remote.clone(), store.clone(), IssueDetailRequest {
                repository: repository.clone(),
                number,
              })
              .await?
          },
        };
        admission.check()?;
        let resource = RecoveryResource {
          repository: repository.clone(),
          kind: RecoveryResourceKind::Issue,
          number,
        };
        let model_id = id.clone();
        let budget = service.budget.clone();
        let mut document = service
          .analyze(Some(admission.clone()), move || {
            IssueDocument::new(model_id, repository, detail.node_id.clone(), detail, budget)
          })
          .await?;
        let mut recovery = None;
        if service.github.recovery_configured() {
          if let Some(draft) = service.github.review_draft(resource.clone()).await? {
            document.restore_draft(&draft)?;
          }
          recovery = service.github.recovery_inspect(resource.clone()).await?;
          if let Some(operation) = document.pending_operation().map(str::to_owned) {
            let terminal = recovery
              .as_ref()
              .filter(|record| record.capture.operation_id == operation)
              .and_then(|record| terminal_outcome(&record.state));
            if let Some(outcome) = terminal {
              let fresh_required = recovery.as_ref().is_some_and(|record| {
                matches!(record.state, RecoveryPhase::UserClosedUnknown { .. })
              });
              service
                .github
                .recovery_settle_draft(
                  resource.clone(),
                  operation,
                  document.resolution_payload(outcome, fresh_required)?,
                )
                .await?;
              document.resolve_pending(outcome, fresh_required)?;
            }
          }
          else if let Some(record) = recovery.as_ref()
            && matches!(
              record.capture.operation,
              RecoveryOperation::ConversationCreate | RecoveryOperation::CommentEdit
            )
            && terminal_outcome(&record.state).is_some()
          {
            service
              .github
              .recovery_acknowledge(resource.clone(), record.capture.operation_id.clone())
              .await?;
          }
        }
        admission.check()?;
        ensure!(!sender.is_closed(), "issue open receiver closed");
        let result = IssueOpen {
          refresh_on_open,
          fresh_required: document.fresh_required(),
          snapshot: document.snapshot(),
          fields: document.fields()?,
          recovery: recovery.clone(),
        };
        let owner = Arc::new(IssueOwner {
          admission,
          document: tokio::sync::Mutex::new(document),
          resource,
          store,
          recovery: Mutex::new(recovery),
          saving: AtomicBool::new(false),
          layout: tokio::sync::Mutex::new(()),
          _lease: lease,
        });
        {
          let mut state = service.state.lock().expect("issue registry");
          ensure!(!state.closed, "issue service closed during open");
          owner.admission.check()?;
          state.document.insert(id.clone(), owner);
        }
        Ok::<_, GithubViewError>(result)
      }
      .await;
      if sender.send(result).is_err() {
        let removed = {
          service
            .state
            .lock()
            .expect("issue registry")
            .document
            .remove(&id)
        };
        drop(removed);
      }
    })?;
    receiver
      .await
      .context("issue open ended without collection")?
  }

  /// Render only indexed content without opening an editor or fetching a
  /// conversation.
  pub async fn preview(
    &self,
    id: DocumentId,
    store: IssueStore,
    request: IssueDetailRequest,
    fallback: Option<forge_github::model::IssueDetail>,
    width: WidthProfile,
  ) -> Result<BufferSnapshot> {
    width.validate()?;
    let number = request.number;
    ensure!(number > 0 && number <= i32::MAX as u64, "invalid issue number");
    let repository = request.repository.clone();
    let detail = match fallback {
      Some(item) => item,
      None => self
        .github
        .cached_detail(store, number)
        .await?
        .context("Issue not indexed yet")?,
    };
    ensure!(detail.number == number && detail.comments.is_empty(), "invalid issue preview");
    let service = self.clone();
    self
      .jobs
      .run(async move {
        let budget = service.budget.clone();
        service
          .analyze(None, move || {
            let document = IssueDocument::at_width(
              id,
              repository,
              detail.node_id.clone(),
              detail,
              budget,
              width,
            )?;
            Ok(document.snapshot())
          })
          .await
      })
      .await
  }

  pub async fn snapshot(&self, id: &DocumentId) -> Result<IssueOpen> {
    let owner = self.get(id)?;
    owner.admission.check()?;
    let document = owner.document.lock().await;
    Ok(IssueOpen {
      refresh_on_open: false,
      fresh_required: document.fresh_required(),
      snapshot: document.snapshot(),
      fields: document.fields()?,
      recovery: owner.recovery.lock().expect("issue recovery").clone(),
    })
  }

  /// Submit all dirty issue fields, including restored drafts.
  pub async fn save(&self, id: &DocumentId, capture: Vec<RegionEdit>) -> Result<IssueSave> {
    self.save_capture(id, capture, None).await
  }

  /// Submit only the selected issue field. Reject an empty, extra or mismatched
  /// capture.
  pub async fn save_field(
    &self,
    id: &DocumentId,
    region: RegionId,
    capture: Vec<RegionEdit>,
  ) -> Result<IssueSave> {
    self.save_capture(id, capture, Some(region)).await
  }

  async fn save_capture(
    &self,
    id: &DocumentId,
    capture: Vec<RegionEdit>,
    region: Option<RegionId>,
  ) -> Result<IssueSave> {
    ensure!(
      capture.iter().all(|field| &field.document == id),
      "capture belongs to another issue"
    );
    self
      .run_owned(id, move |service, owner| async move {
        service.execute_save(owner, capture, region).await
      })
      .await
  }

  /// Publish a reply or edit a viewer-owned comment through the same recovery
  /// queue.
  pub async fn comment(
    &self,
    id: &DocumentId,
    comment_id: Option<u64>,
    body: String,
    operation_id: String,
  ) -> Result<IssueReply> {
    self
      .run_owned(id, move |service, owner| async move {
        service
          .execute_reply(&owner, comment_id, body, operation_id)
          .await
      })
      .await
  }

  async fn execute_reply(
    &self,
    owner: &IssueOwner,
    comment_id: Option<u64>,
    body: String,
    operation_id: String,
  ) -> Result<IssueReply> {
    let node_id = {
      let document = owner.document.lock().await;
      owner.admission.check()?;
      if document.pending_operation().is_some()
        || document.fresh_required()
        || document
          .fields()?
          .iter()
          .any(|field| field.dirty || field.uncertain || field.conflict)
      {
        return Ok(IssueReply::rejected("save or recover issue fields before posting comments"));
      }
      if comment_id.is_some_and(|id| !document.owns_comment(id)) {
        return Ok(IssueReply::rejected("This comment is unavailable for editing"));
      }
      document.node_id.clone()
    };
    if let Some(record) = owner.recovery.lock().expect("issue recovery").as_ref() {
      if terminal_outcome(&record.state).is_none() {
        return Ok(IssueReply {
          outcome: SaveOutcome::Uncertain,
          diagnostic: Some("issue requires recovery before posting comments".into()),
          recovery: Some(record.clone()),
        });
      }
      if record.capture.operation_id == operation_id
        && !matches!(record.state, RecoveryPhase::Rejected { .. })
      {
        return Ok(IssueReply::rejected("issue operation has already settled"));
      }
    }
    if body.trim().is_empty() || body.contains('\0') {
      return Ok(IssueReply::rejected("invalid issue comment body"));
    }
    let mut result = self
      .submit_change(owner, node_id, &operation_id, None, match comment_id {
        Some(comment_id) => ReviewMutation::ConversationEdit { comment_id, body },
        None => ReviewMutation::ConversationCreate { body },
      })
      .await?;
    *owner.recovery.lock().expect("issue recovery") = result.recovery.clone();
    if result.outcome != SaveOutcome::Uncertain
      && result
        .recovery
        .as_ref()
        .is_some_and(|record| record.capture.operation_id == operation_id)
      && let Err(error) = self
        .github
        .recovery_acknowledge(owner.resource.clone(), operation_id)
        .await
    {
      // Keep the remote outcome when removing the recovery record fails.
      result.diagnostic =
        Some(format!("Issue reply recovery record could not be removed: {error}"));
    }
    Ok(result)
  }

  async fn execute_save(
    &self,
    owner: Arc<IssueOwner>,
    capture: Vec<RegionEdit>,
    region: Option<RegionId>,
  ) -> Result<IssueSave> {
    let (mutation, operation, sequence, node_id) = {
      let mut document = owner.document.lock().await;
      owner.admission.check()?;
      ensure!(
        !document.fresh_required()
          && document.pending_operation().is_none()
          && owner
            .recovery
            .lock()
            .expect("issue recovery")
            .as_ref()
            .is_none_or(|record| terminal_outcome(&record.state).is_some()),
        "issue requires recovery or a fresh observation before saving"
      );
      let Some(mutation) = document.capture_save(capture, region.as_ref())?
      else {
        self
          .github
          .review_draft_write(owner.resource.clone(), document.draft_payload()?)
          .await?;
        return Ok(IssueSave {
          fresh_required: document.fresh_required(),
          fields: document.fields()?,
          recovery: None,
          diagnostic: None,
        });
      };
      let operation = document
        .pending_operation()
        .context("issue save capture omitted operation identity")?
        .to_owned();
      let sequence = document.pending_sequence();
      if let Err(failure) = self
        .github
        .review_draft_write(owner.resource.clone(), document.draft_payload()?)
        .await
      {
        document.complete_save(SaveOutcome::Rejected)?;
        return Err(failure.into());
      }
      (mutation, operation, sequence, document.node_id.clone())
    };
    let IssueReply {
      outcome,
      recovery,
      diagnostic,
    } = self
      .submit_change(&owner, node_id, &operation, Some(sequence), mutation)
      .await?;
    let mut document = owner.document.lock().await;
    let draft = document.settlement_payload(outcome)?;
    if recovery
      .as_ref()
      .is_some_and(|record| record.capture.operation_id == operation)
      && outcome != SaveOutcome::Uncertain
    {
      self
        .github
        .recovery_settle_draft(owner.resource.clone(), operation, draft)
        .await?;
    }
    else {
      self
        .github
        .review_draft_write(owner.resource.clone(), draft)
        .await?;
    }
    document.complete_save(outcome)?;
    *owner.recovery.lock().expect("issue recovery") = recovery.clone();
    Ok(IssueSave {
      fresh_required: document.fresh_required(),
      fields: document.fields()?,
      recovery,
      diagnostic,
    })
  }

  async fn submit_change(
    &self,
    owner: &IssueOwner,
    node_id: String,
    operation: &str,
    sequence: Option<u64>,
    mutation: ReviewMutation,
  ) -> Result<IssueReply> {
    let submitted = async {
      let actor = self
        .remote
        .read_actor(owner.resource.repository.clone())
        .await?;
      self
        .github
        .review_mutation(self.remote.clone(), ReviewMutationRequest {
          parent_node_id: Some(node_id),
          resource: owner.resource.clone(),
          operation_id: operation.to_owned(),
          actor_node_id: actor.node_id,
          edit_sequence: sequence,
          draft_target: sequence.map(|_| "issue_document".into()),
          mutation,
        })
        .await
    }
    .await;
    let (recovery, diagnostic) = match submitted {
      Ok(record) => (Some(record), None),
      Err(failure) => (
        self.github.recovery_inspect(owner.resource.clone()).await?,
        Some(format!("{failure:#}").chars().take(8192).collect()),
      ),
    };
    let matching = recovery
      .as_ref()
      .filter(|record| record.capture.operation_id == operation);
    let diagnostic = diagnostic.or_else(|| match &matching?.state {
      RecoveryPhase::Rejected { diagnostic } | RecoveryPhase::OutcomeUnknown { diagnostic } => {
        Some(diagnostic.clone())
      },
      _ => None,
    });
    let outcome = matching
      .and_then(|record| terminal_outcome(&record.state))
      .unwrap_or_else(|| {
        if matching.is_some() {
          SaveOutcome::Uncertain
        }
        else {
          SaveOutcome::Rejected
        }
      });
    Ok(IssueReply {
      outcome,
      recovery,
      diagnostic,
    })
  }

  pub async fn refresh(&self, id: &DocumentId) -> Result<IssueUpdate> {
    self
      .run_owned(id, move |service, owner| async move {
        let detail = service
          .github
          .fetch_detail(service.remote.clone(), owner.store.clone(), IssueDetailRequest {
            repository: owner.resource.repository.clone(),
            number: owner.resource.number,
          })
          .await?;
        let capture = {
          let mut document = owner.document.lock().await;
          owner.admission.check()?;
          refresh::capture_refresh(&mut document, &detail)?
        };
        let revision = capture.revision;
        let (detail, rows, width) = service
          .analyze(Some(owner.admission.clone()), move || {
            let rows = crate::issues::render::render(&detail, capture.fields, &capture.width)?;
            Ok((detail, rows, capture.width))
          })
          .await?;
        let mut document = owner.document.lock().await;
        owner.admission.check()?;
        let mut prepared = refresh::prepare_refresh(&mut document, revision, width, detail, rows)?;
        service
          .github
          .review_draft_write(owner.resource.clone(), prepared.take_draft())
          .await?;
        let patch = prepared.commit();
        Ok(IssueUpdate {
          patch,
          fields: document.fields()?,
          recovery: owner.recovery.lock().expect("issue recovery").clone(),
          fresh_required: document.fresh_required(),
        })
      })
      .await
  }

  pub async fn resolve(
    &self,
    id: &DocumentId,
    operation_id: String,
    decision: forge_github::review_mutation::RecoveryResolution,
  ) -> Result<IssueSave> {
    use forge_github::review_mutation::RecoveryResolution;
    self
      .run_owned(id, move |service, owner| async move {
        let reply = {
          let document = owner.document.lock().await;
          let reply = document.pending_operation().is_none()
            && owner
              .recovery
              .lock()
              .expect("issue recovery")
              .as_ref()
              .is_some_and(|record| {
                record.capture.operation_id == operation_id
                  && matches!(
                    record.capture.operation,
                    RecoveryOperation::ConversationCreate | RecoveryOperation::CommentEdit
                  )
              });
          ensure!(
            reply || document.pending_operation() == Some(operation_id.as_str()),
            "issue recovery operation is stale"
          );
          reply
        };
        let record = service
          .github
          .recovery_inspect(owner.resource.clone())
          .await?;
        let matching = record
          .as_ref()
          .filter(|record| record.capture.operation_id == operation_id);
        if reply {
          ensure!(
            matching.is_some_and(|record| matches!(
              record.capture.operation,
              RecoveryOperation::ConversationCreate | RecoveryOperation::CommentEdit
            )),
            "issue reply recovery record changed"
          );
        }
        let recovery = if let Some(record) = matching {
          if terminal_outcome(&record.state).is_some() {
            Some(record.clone())
          }
          else {
            Some(
              service
                .github
                .recovery_resolve(
                  service.remote.clone(),
                  owner.resource.clone(),
                  operation_id.clone(),
                  decision.clone(),
                )
                .await?,
            )
          }
        }
        else {
          ensure!(
            matches!(decision, RecoveryResolution::CloseUnknown),
            "missing issue recovery record requires explicit close unknown"
          );
          None
        };
        if reply {
          service
            .github
            .recovery_acknowledge(owner.resource.clone(), operation_id)
            .await?;
          *owner.recovery.lock().expect("issue recovery") = recovery.clone();
          let document = owner.document.lock().await;
          return Ok(IssueSave {
            fields: document.fields()?,
            recovery,
            diagnostic: None,
            fresh_required: document.fresh_required(),
          });
        }
        let outcome = recovery
          .as_ref()
          .and_then(|record| terminal_outcome(&record.state))
          .unwrap_or(SaveOutcome::Rejected);
        let fresh_required = recovery
          .as_ref()
          .is_none_or(|record| matches!(record.state, RecoveryPhase::UserClosedUnknown { .. }));
        let mut document = owner.document.lock().await;
        ensure!(
          document.pending_operation() == Some(operation_id.as_str()),
          "issue recovery capture changed"
        );
        let payload = document.resolution_payload(outcome, fresh_required)?;
        if recovery.is_some() {
          service
            .github
            .recovery_settle_draft(owner.resource.clone(), operation_id, payload)
            .await?;
        }
        else {
          service
            .github
            .review_draft_write(owner.resource.clone(), payload)
            .await?;
        }
        document.resolve_pending(outcome, fresh_required)?;
        *owner.recovery.lock().expect("issue recovery") = recovery.clone();
        Ok(IssueSave {
          fields: document.fields()?,
          recovery,
          diagnostic: None,
          fresh_required,
        })
      })
      .await
  }

  pub async fn close_collected(&self, id: &DocumentId) -> bool {
    let existed = self.admission.cancel(id);
    let removed = {
      self
        .state
        .lock()
        .expect("issue registry")
        .document
        .remove(id)
    };
    drop(removed);
    self.admission.wait_closed(id).await;
    existed
  }

  pub fn close(&self) {
    self.admission.cancel_all();
    self.jobs.close();
    let document = {
      let mut state = self.state.lock().expect("issue registry");
      state.closed = true;
      std::mem::take(&mut state.document)
    };
    drop(document);
  }

  pub async fn shutdown(&self, timeout: std::time::Duration) -> Result<()> {
    self.close();
    self.jobs.shutdown(timeout).await
  }

  async fn analyze<Output: Send + 'static>(
    &self,
    admission: Option<Arc<DocumentAdmission>>,
    work: impl FnOnce() -> Result<Output> + Send + 'static,
  ) -> Result<Output> {
    use forge_syntax::workers::{WorkBudget, WorkPriority};
    let (sender, receiver) = oneshot::channel();
    let ticket = self
      .analysis
      .submit(
        WorkPriority::Foreground,
        WorkBudget::new(Some(std::time::Instant::now() + std::time::Duration::from_secs(10))),
        move |budget| {
          let result = (|| {
            if let Some(owner) = &admission {
              owner.check()?;
            }
            budget.check().map_err(GithubViewError::AnalysisStopped)?;
            let result = work()?;
            if let Some(owner) = &admission {
              owner.check()?;
            }
            budget.check().map_err(GithubViewError::AnalysisStopped)?;
            Ok(result)
          })();
          let _ = sender.send(result);
        },
      )
      .map_err(GithubViewError::from)?;
    let result = receiver
      .await
      .context("issue analysis ended without collection")?;
    ticket.completed().await;
    result
  }

  fn get(&self, id: &DocumentId) -> Result<Arc<IssueOwner>> {
    self
      .state
      .lock()
      .expect("issue registry")
      .document
      .get(id)
      .cloned()
      .context("unknown issue document")
  }

  /// Run one remote operation per issue. The operation finishes and releases
  /// the issue even if the caller goes away, and the issue is free again before
  /// the caller gets the result.
  async fn run_owned<Output, Work>(
    &self,
    id: &DocumentId,
    work: impl FnOnce(Self, Arc<IssueOwner>) -> Work,
  ) -> Result<Output>
  where
    Output: Send + 'static,
    Work: Future<Output = Result<Output>> + Send + 'static,
  {
    let owner = self.get(id)?;
    let guard = IssueSaveGuard::acquire(&owner)?;
    let work = work(self.clone(), owner);
    self
      .jobs
      .run(async move {
        let result = work.await;
        drop(guard);
        result
      })
      .await
  }

  pub async fn view(
    &self,
    id: &DocumentId,
    view: ViewId,
    width: WidthProfile,
  ) -> Result<Option<BufferPatch>> {
    let owner = self.get(id)?;
    let _layout = owner.layout.lock().await;
    let capture = {
      let mut document = owner.document.lock().await;
      owner.admission.check()?;
      view::prepare_view(&mut document, view, width)?
    };
    self.render_view(&owner, capture).await
  }

  async fn close_view(&self, id: &DocumentId, view: &ViewId) -> Result<Option<BufferPatch>> {
    let owner = self.get(id)?;
    let _layout = owner.layout.lock().await;
    let capture = {
      let mut document = owner.document.lock().await;
      owner.admission.check()?;
      view::prepare_close_view(&mut document, view)?
    };
    self.render_view(&owner, capture).await
  }

  pub async fn act(&self, input: DocumentInput) -> Result<IssueBrowserRequest> {
    let owner = self.get(&input.document)?;
    let mut document = owner.document.lock().await;
    owner.admission.check()?;
    view::act(&mut document, input)
  }

  async fn render_view(
    &self,
    owner: &IssueOwner,
    capture: Option<crate::issues::document::view::IssueViewCapture>,
  ) -> Result<Option<BufferPatch>> {
    let Some(capture) = capture
    else {
      return Ok(None);
    };
    let (capture, rows) = self
      .analyze(Some(owner.admission.clone()), move || {
        let mut capture = capture;
        let fields = std::mem::take(&mut capture.fields);
        let rows = crate::issues::render::render(&capture.detail, fields, &capture.width)?;
        Ok((capture, rows))
      })
      .await?;
    let mut document = owner.document.lock().await;
    owner.admission.check()?;
    view::adopt_view(&mut document, capture, rows)
  }
}
#[commands]
impl IssueDocumentService {
  #[command("github.issue.document")]
  async fn document(&self, request: IssueRequest) -> Result<IssueDocumentResult> {
    let github = &self.github;
    let remote = &self.remote;
    let result = match request {
      IssueRequest::ConversationHead { repository, number } => {
        let head = remote
          .conversation_head(&repository, number)
          .await
          .map_err(GithubError::from)?;
        IssueDocumentResult::ConversationHead(head)
      },
      IssueRequest::UploadImage { repository, path, digest } => {
        let image = remote
          .upload_image(&repository, path, digest)
          .await
          .map_err(GithubError::from)?;
        IssueDocumentResult::UploadedImage(image)
      },
      IssueRequest::Projects { repository, number } => {
        IssueDocumentResult::Projects(github.projects(remote.clone(), repository, number).await?)
      },
      IssueRequest::ProjectChange { repository, number, baseline, mode, change } => {
        let edit = ProjectEdit { change, baseline, mode };
        IssueDocumentResult::ProjectChange(self.project_change(repository, number, edit).await?)
      },
      IssueRequest::Choices { repository, field } => {
        let choices = remote
          .header_choices(&repository, field)
          .await
          .map_err(GithubError::from)?;
        IssueDocumentResult::Choices(choices)
      },
      IssueRequest::Open { document, database, repository, number } => {
        let store = issue_store(database, &repository)?;
        IssueDocumentResult::Open(self.open(document, store, repository, number).await?)
      },
      IssueRequest::Preview { document, database, repository, number, summary, width } => {
        let store = issue_store(database, &repository)?;
        let detail = IssueDetailRequest { repository, number };
        IssueDocumentResult::Snapshot(
          self.preview(document, store, detail, summary.map(|item| *item), width).await?,
        )
      },
      IssueRequest::Snapshot { document } => {
        IssueDocumentResult::Open(self.snapshot(&document).await?)
      },
      IssueRequest::Save { document, capture, region } => {
        IssueDocumentResult::Save(match region {
          Some(region) => self.save_field(&document, region, capture).await?,
          None => self.save(&document, capture).await?,
        })
      },
      IssueRequest::Reply { document, comment_id, body, operation_id } => {
        IssueDocumentResult::Reply(self.comment(&document, comment_id, body, operation_id).await?)
      },
      IssueRequest::Refresh { document } => {
        IssueDocumentResult::Refresh(self.refresh(&document).await?)
      },
      IssueRequest::View { document, view, width } => {
        IssueDocumentResult::View(self.view(&document, view, width).await?)
      },
      IssueRequest::CloseView { document, view } => {
        IssueDocumentResult::View(self.close_view(&document, &view).await?)
      },
      IssueRequest::Act { input } => IssueDocumentResult::Browser(self.act(input).await?),
      IssueRequest::Resolve { document, operation_id, resolution } => {
        IssueDocumentResult::Save(self.resolve(&document, operation_id, resolution).await?)
      },
      IssueRequest::Close { document } => IssueDocumentResult::Close {
        collected: self.close_collected(&document).await,
      },
    };
    Ok(result)
  }

  #[command("github.issue.sync")]
  async fn sync(&self, params: IssueSyncRequest, context: &RequestContext) -> Result<SyncOutcome> {
    let store = issue_store(params.database, &params.request.repository)?;
    let remote = self.remote.clone();
    if !params.progress {
      return Ok(self.github.sync(remote, store, params.request, None).await?);
    }
    let (sender, mut progress) = tokio::sync::watch::channel(SyncProgress::default());
    let sync = self.github.sync(remote, store, params.request, Some(sender));
    tokio::pin!(sync);
    loop {
      tokio::select! {
        biased;
        result = &mut sync => return Ok(result?),
        changed = progress.changed() => {
          if changed.is_err() {
            return Ok(sync.await?);
          }
          let update = progress.borrow_and_update().clone();
          let event = RequestEvent::new(context.id(), RequestEventName::GithubIssueSyncProgress, update)
            .map_err(GithubViewError::ProgressEncode)?;
          context.sender().send_progress(event).map_err(GithubViewError::ProgressSend)?;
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
      Ok(ProjectEditOutcome::Unchanged) => Err(GithubViewError::ProjectChangeUnchanged),
      Ok(ProjectEditOutcome::Conflict) => Err(GithubViewError::ProjectChangeConflict),
      Err(error) if mode == ProjectEditMode::Apply && error.is_not_started() => {
        Err(GithubViewError::ProjectChangeNotStarted(Box::new(error)))
      },
      Err(error) => Err(error.into()),
    }
  }
}

/// Construct the editor's issue cache with the same lock deadline for previews
/// and synchronization.
fn issue_store(database: PathBuf, repository: &GithubRepositoryId) -> Result<IssueStore> {
  Ok(IssueStore::new(database, &repository.repository_name(), IssueStore::DEFAULT_LOCK_TIMEOUT)?)
}

fn terminal_outcome(phase: &RecoveryPhase) -> Option<SaveOutcome> {
  match phase {
    RecoveryPhase::Confirmed { .. } | RecoveryPhase::UserLinked { .. } => {
      Some(SaveOutcome::Confirmed)
    },
    RecoveryPhase::Rejected { .. } | RecoveryPhase::UserClosedUnknown { .. } => {
      Some(SaveOutcome::Rejected)
    },
    _ => None,
  }
}
