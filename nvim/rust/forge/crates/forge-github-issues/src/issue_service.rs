use crate::error::{Context, IssueDocumentError, Result, ensure};
use crate::issue::{IssueDocument, IssueEditResult, IssueFieldState};
use forge_buffer::{
    admission::{DocumentAdmission, DocumentAdmissionStore},
    edit::{EditBudget, RegionEdit, SaveOutcome},
    identity::{DocumentId, RegionId},
    patch::BufferSnapshot,
    width::WidthProfile,
};
use forge_github::{
    issue_store::IssueStore,
    model::GithubRepositoryId,
    recovery::{
        RecoveryOperation, RecoveryPhase, RecoveryRecord, RecoveryResource, RecoveryResourceKind,
    },
    remote::{GithubRemote, IssueDetailRequest},
    review_mutation::{GithubReviewWriteRemote, ReviewMutation, ReviewMutationRequest},
    service::{GithubService, IssueOperation, IssueResult},
};
use serde::Serialize;
use std::{
    collections::{HashMap, HashSet},
    future::Future,
    sync::{
        Arc, Mutex, Weak,
        atomic::{AtomicBool, Ordering},
    },
};
use tokio::{
    sync::{OwnedSemaphorePermit, Semaphore, oneshot},
    task::JoinSet,
};

#[derive(Debug, Default)]
pub struct IssueShutdown {
    pub unfinished_jobs: usize,
    pub failed_jobs: usize,
    /// Worker exit errors retained for the service owner after shutdown.
    pub failures: Vec<Arc<tokio::task::JoinError>>,
}

const MAX_JOBS: usize = 32;
#[derive(Clone)]
pub struct IssueDocumentService {
    github: GithubService,
    analysis: Arc<forge_syntax::workers::AnalysisPool>,
    budget: EditBudget,
    admission: Arc<DocumentAdmissionStore>,
    state: Arc<Mutex<IssueServiceState>>,
    jobs: Arc<Semaphore>,
}
#[derive(Default)]
struct IssueServiceState {
    closed: bool,
    document: HashMap<DocumentId, Arc<IssueOwner>>,
    resource: HashSet<(GithubRepositoryId, u64)>,
    stale_preview: HashMap<(GithubRepositoryId, u64), String>,
    task: JoinSet<()>,
    failure: Vec<Arc<tokio::task::JoinError>>,
}
struct IssueOwner {
    admission: Arc<DocumentAdmission>,
    document: tokio::sync::Mutex<IssueDocument>,
    remote: Arc<dyn GithubReviewWriteRemote>,
    resource: RecoveryResource,
    store: IssueStore,
    recovery: Mutex<Option<RecoveryRecord>>,
    saving: AtomicBool,
    layout: tokio::sync::Mutex<()>,
    lease: IssueResourceLease,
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
    pub fresh_required: bool,
    pub snapshot: BufferSnapshot,
    pub fields: Vec<IssueFieldState>,
    pub recovery: Option<RecoveryRecord>,
}
#[derive(Serialize)]
pub struct IssueSave {
    pub fresh_required: bool,
    pub fields: Vec<IssueFieldState>,
    pub recovery: Option<RecoveryRecord>,
    pub diagnostic: Option<String>,
}

/// A reply settles independently of the editable issue fields.
#[derive(Serialize)]
pub struct IssueReply {
    #[serde(serialize_with = "serialize_outcome")]
    pub outcome: SaveOutcome,
    pub recovery: Option<RecoveryRecord>,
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
    pub patch: Option<forge_buffer::patch::BufferPatch>,
    pub fields: Vec<IssueFieldState>,
    pub recovery: Option<RecoveryRecord>,
    pub fresh_required: bool,
}

impl IssueDocumentService {
    pub fn new(
        github: GithubService,
        budget: EditBudget,
        analysis: Arc<forge_syntax::workers::AnalysisPool>,
    ) -> Self {
        Self {
            github,
            analysis,
            budget,
            admission: Arc::default(),
            state: Arc::default(),
            jobs: Arc::new(Semaphore::new(MAX_JOBS)),
        }
    }
    pub async fn open(
        &self,
        id: DocumentId,
        store: IssueStore,
        repository: GithubRepositoryId,
        number: u64,
        remote: Arc<dyn GithubReviewWriteRemote>,
    ) -> Result<IssueOpen> {
        ensure!(
            number > 0 && number <= i32::MAX as u64,
            "invalid issue number"
        );
        let admission = Arc::new(self.admission.admit(id.clone())?);
        let job = self.admit_job(4096)?;
        let key = (repository.clone(), number);
        {
            let mut state = self.state.lock().expect("issue registry");
            ensure!(!state.closed, "issue service is closed");
            ensure!(
                state.resource.insert(key.clone()),
                "issue already has an open document"
            );
        }
        let lease = IssueResourceLease {
            state: Arc::downgrade(&self.state),
            key,
        };
        let service = self.clone();
        let (sender, receiver) = oneshot::channel();
        self.spawn(async move {
            let _job = job;
            let result = async {
                let detail = service
                    .github
                    .fetch_issue_document(
                        remote.clone(),
                        store.clone(),
                        IssueDetailRequest {
                            repository: repository.clone(),
                            number,
                        },
                    )
                    .await?;
                admission.check()?;
                let resource = RecoveryResource {
                    repository: repository.clone(),
                    kind: RecoveryResourceKind::Issue,
                    number,
                };
                let model_id = id.clone();
                let budget = service.budget.clone();
                let mut document = service
                    .analyze(Some(admission.clone()), 8 * 1024 * 1024, move || {
                        IssueDocument::new(
                            model_id,
                            repository,
                            detail.node_id.clone(),
                            detail,
                            budget,
                        )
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
                    } else if let Some(record) = recovery.as_ref()
                        && matches!(
                            record.capture.operation,
                            RecoveryOperation::ConversationCreate | RecoveryOperation::CommentEdit
                        )
                        && terminal_outcome(&record.state).is_some()
                    {
                        service
                            .github
                            .recovery_acknowledge(
                                resource.clone(),
                                record.capture.operation_id.clone(),
                            )
                            .await?;
                    }
                }
                admission.check()?;
                ensure!(!sender.is_closed(), "issue open receiver closed");
                let result = IssueOpen {
                    fresh_required: document.fresh_required(),
                    snapshot: document.snapshot(),
                    fields: document.fields()?,
                    recovery: recovery.clone(),
                };
                let owner = Arc::new(IssueOwner {
                    admission,
                    document: tokio::sync::Mutex::new(document),
                    remote,
                    resource,
                    store,
                    recovery: Mutex::new(recovery),
                    saving: AtomicBool::new(false),
                    layout: tokio::sync::Mutex::new(()),
                    lease,
                });
                {
                    let mut state = service.state.lock().expect("issue registry");
                    ensure!(!state.closed, "issue service closed during open");
                    owner.admission.check()?;
                    state.stale_preview.remove(&owner.lease.key);
                    state.document.insert(id.clone(), owner);
                }
                Ok::<_, IssueDocumentError>(result)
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

    /// Render a picker snapshot without occupying an editor slot or touching draft recovery.
    ///
    /// Reuse the cached conversation when it matches the selected row's update time.
    /// Otherwise fetch and cache the remote issue before projecting it at the picker width.
    pub async fn preview(
        &self,
        id: DocumentId,
        store: IssueStore,
        request: IssueDetailRequest,
        updated_at: Option<String>,
        width: WidthProfile,
        remote: Arc<dyn GithubRemote>,
    ) -> Result<BufferSnapshot> {
        width.validate()?;
        let number = request.number;
        ensure!(
            number > 0 && number <= i32::MAX as u64,
            "invalid issue number"
        );
        let job = self.admit_job(4096)?;
        let repository = request.repository.clone();
        let key = (repository.clone(), number);
        let stale = self
            .state
            .lock()
            .expect("issue registry")
            .stale_preview
            .get(&key)
            .cloned();
        let cached = if let Some(timestamp) =
            updated_at.filter(|value| stale.is_none() && !value.is_empty())
        {
            let result = self
                .github
                .execute(store.clone(), IssueOperation::Detail { number })
                .await?;
            let IssueResult::Detail(entry) = result else {
                return Err("unexpected issue detail response".into());
            };
            entry
                .item
                .filter(|item| item.number == number && item.updated_at == timestamp)
        } else {
            None
        };
        let detail = match cached {
            Some(detail) => detail,
            None => {
                let detail = self
                    .github
                    .fetch_issue_document(remote, store, request)
                    .await?;
                // A later post may have invalidated the preview while this read was in flight.
                if let Some(operation) = stale {
                    let mut state = self.state.lock().expect("issue registry");
                    if state.stale_preview.get(&key) == Some(&operation) {
                        state.stale_preview.remove(&key);
                    }
                }
                detail
            }
        };
        let budget = self.budget.clone();
        self.analyze(None, 8 * 1024 * 1024, move || {
            let _job = job;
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
    }

    pub async fn snapshot(&self, id: &DocumentId) -> Result<IssueOpen> {
        let owner = self.get(id)?;
        owner.admission.check()?;
        let document = owner.document.lock().await;
        Ok(IssueOpen {
            fresh_required: document.fresh_required(),
            snapshot: document.snapshot(),
            fields: document.fields()?,
            recovery: owner.recovery.lock().expect("issue recovery").clone(),
        })
    }
    pub async fn edit(&self, edit: RegionEdit) -> Result<IssueEditResult> {
        let owner = self.get(&edit.document)?;
        owner.admission.check()?;
        let job = self.admit_job(edit.text.len().saturating_add(4096))?;
        let service = self.clone();
        let (sender, receiver) = oneshot::channel();
        self.spawn(async move {
            let _job = job;
            let result = async {
                let mut document = owner.document.lock().await;
                owner.admission.check()?;
                let mut prepared = document.prepare_edit(edit)?;
                service
                    .github
                    .review_draft_write(owner.resource.clone(), prepared.take_draft())
                    .await?;
                Ok::<_, IssueDocumentError>(prepared.commit())
            }
            .await;
            let _ = sender.send(result);
        })?;
        receiver
            .await
            .context("issue edit ended without durable collection")?
    }

    /// Submit all dirty issue fields, including restored drafts.
    pub async fn save(&self, id: &DocumentId, capture: Vec<RegionEdit>) -> Result<IssueSave> {
        self.save_capture(id, capture, None).await
    }

    /// Submit only the selected issue field. Reject an empty, extra or mismatched capture.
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
        let bytes = capture
            .iter()
            .try_fold(4096usize, |bytes, field| {
                bytes.checked_add(field.text.len())
            })
            .context("issue capture byte count overflow")?;
        let owner = self.get(id)?;
        let guard = IssueSaveGuard::acquire(&owner)?;
        let job = self.admit_job(bytes)?;
        let service = self.clone();
        let (sender, receiver) = oneshot::channel();
        self.spawn(async move {
            let _job = job;
            let result = service.execute_save(owner, capture, region).await;
            drop(guard);
            let _ = sender.send(result);
        })?;
        receiver
            .await
            .context("issue save ended without collection")?
    }

    /// Post one explicitly submitted conversation comment through the issue's durable queue.
    pub async fn reply(
        &self,
        id: &DocumentId,
        body: String,
        operation_id: String,
    ) -> Result<IssueReply> {
        self.comment(id, None, body, operation_id).await
    }

    /// Publish a reply or edit a viewer-owned comment through the same recovery queue.
    pub async fn comment(
        &self,
        id: &DocumentId,
        comment_id: Option<u64>,
        body: String,
        operation_id: String,
    ) -> Result<IssueReply> {
        let owner = self.get(id)?;
        let guard = IssueSaveGuard::acquire(&owner)?;
        let job = self.admit_job(body.len())?;
        let service = self.clone();
        let (sender, receiver) = oneshot::channel();
        self.spawn(async move {
            let _job = job;
            let result = service
                .execute_reply(&owner, comment_id, body, operation_id)
                .await;
            drop(guard);
            let _ = sender.send(result);
        })?;
        receiver
            .await
            .context("issue reply ended without collection")?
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
                return Ok(IssueReply::rejected(
                    "save or recover issue fields before posting comments",
                ));
            }
            if comment_id.is_some_and(|id| !document.owns_comment(id)) {
                return Ok(IssueReply::rejected(
                    "This comment is unavailable for editing",
                ));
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
            .dispatch(
                owner,
                node_id,
                &operation_id,
                None,
                match comment_id {
                    Some(comment_id) => ReviewMutation::ConversationEdit { comment_id, body },
                    None => ReviewMutation::ConversationCreate { body },
                },
            )
            .await?;
        *owner.recovery.lock().expect("issue recovery") = result.recovery.clone();
        if result.outcome != SaveOutcome::Rejected {
            self.invalidate_preview(owner, &operation_id);
        }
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
            // Keep the remote outcome even if the local terminal journal could not be retired.
            result.diagnostic = Some(format!("Issue reply journal requires recovery: {error}"));
        }
        Ok(result)
    }

    fn invalidate_preview(&self, owner: &IssueOwner, operation: &str) {
        self.state
            .lock()
            .expect("issue registry")
            .stale_preview
            .insert(owner.lease.key.clone(), operation.to_owned());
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
            let Some(mutation) = document.capture_save(capture, region.as_ref())? else {
                self.github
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
            .dispatch(&owner, node_id, &operation, Some(sequence), mutation)
            .await?;
        let mut document = owner.document.lock().await;
        let draft = document.settlement_payload(outcome)?;
        if recovery
            .as_ref()
            .is_some_and(|record| record.capture.operation_id == operation)
            && outcome != SaveOutcome::Uncertain
        {
            self.github
                .recovery_settle_draft(owner.resource.clone(), operation, draft)
                .await?;
        } else {
            self.github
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

    async fn dispatch(
        &self,
        owner: &IssueOwner,
        node_id: String,
        operation: &str,
        sequence: Option<u64>,
        mutation: ReviewMutation,
    ) -> Result<IssueReply> {
        let request = async {
            let actor = owner
                .remote
                .read_actor(owner.resource.repository.clone())
                .await?;
            self.github
                .review_mutation(
                    owner.remote.clone(),
                    ReviewMutationRequest {
                        parent_node_id: Some(node_id),
                        resource: owner.resource.clone(),
                        operation_id: operation.to_owned(),
                        actor_node_id: actor.node_id,
                        edit_sequence: sequence,
                        draft_target: sequence.map(|_| "issue_document".into()),
                        mutation,
                    },
                )
                .await
        }
        .await;
        let (recovery, diagnostic) = match request {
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
            RecoveryPhase::Rejected { diagnostic }
            | RecoveryPhase::OutcomeUnknown { diagnostic } => Some(diagnostic.clone()),
            _ => None,
        });
        let outcome = matching
            .and_then(|record| terminal_outcome(&record.state))
            .unwrap_or_else(|| {
                if matching.is_some() {
                    SaveOutcome::Uncertain
                } else {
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
        let owner = self.get(id)?;
        let guard = IssueSaveGuard::acquire(&owner)?;
        let job = self.admit_job(4096)?;
        let service = self.clone();
        let (sender, receiver) = oneshot::channel();
        self.spawn(async move {
            let _job = job;
            let _guard = guard;
            let result = async {
                let detail = service
                    .github
                    .fetch_issue_document(
                        owner.remote.clone(),
                        owner.store.clone(),
                        IssueDetailRequest {
                            repository: owner.resource.repository.clone(),
                            number: owner.resource.number,
                        },
                    )
                    .await?;
                let capture = {
                    let mut document = owner.document.lock().await;
                    owner.admission.check()?;
                    document.capture_refresh(&detail)?
                };
                let revision = capture.revision;
                let (detail, projection, width) = service
                    .analyze(Some(owner.admission.clone()), 16 * 1024 * 1024, move || {
                        let projection = crate::issue_presentation::project(
                            &detail,
                            capture.fields,
                            &capture.width,
                        )?;
                        Ok((detail, projection, capture.width))
                    })
                    .await?;
                let mut document = owner.document.lock().await;
                owner.admission.check()?;
                let mut prepared = document.prepare_refresh(revision, width, detail, projection)?;
                service
                    .github
                    .review_draft_write(owner.resource.clone(), prepared.take_draft())
                    .await?;
                let patch = prepared.commit();
                service
                    .state
                    .lock()
                    .expect("issue registry")
                    .stale_preview
                    .remove(&owner.lease.key);
                Ok(IssueUpdate {
                    patch,
                    fields: document.fields()?,
                    recovery: owner.recovery.lock().expect("issue recovery").clone(),
                    fresh_required: document.fresh_required(),
                })
            }
            .await;
            let _ = sender.send(result);
        })?;
        receiver
            .await
            .context("issue refresh ended without collection")?
    }
    pub async fn resolve(
        &self,
        id: &DocumentId,
        operation_id: String,
        decision: forge_github::review_mutation::RecoveryResolution,
    ) -> Result<IssueSave> {
        use forge_github::review_mutation::RecoveryResolution;
        let owner = self.get(id)?;
        let guard = IssueSaveGuard::acquire(&owner)?;
        let job = self.admit_job(4096)?;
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
                                RecoveryOperation::ConversationCreate
                                    | RecoveryOperation::CommentEdit
                            )
                    });
            ensure!(
                reply || document.pending_operation() == Some(operation_id.as_str()),
                "issue recovery operation is stale"
            );
            reply
        };
        let service = self.clone();
        let (sender, receiver) = oneshot::channel();
        self.spawn(async move {
            let _job = job;
            let _guard = guard;
            let result = async {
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
                    } else {
                        Some(
                            service
                                .github
                                .recovery_resolve(
                                    owner.remote.clone(),
                                    owner.resource.clone(),
                                    operation_id.clone(),
                                    decision.clone(),
                                )
                                .await?,
                        )
                    }
                } else {
                    ensure!(
                        matches!(decision, RecoveryResolution::CloseUnknown),
                        "missing issue journal requires explicit close unknown"
                    );
                    None
                };
                if reply {
                    service.invalidate_preview(&owner, &operation_id);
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
                let fresh_required = recovery.as_ref().is_none_or(|record| {
                    matches!(record.state, RecoveryPhase::UserClosedUnknown { .. })
                });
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
                } else {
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
            }
            .await;
            let _ = sender.send(result);
        })?;
        receiver
            .await
            .context("issue recovery ended without collection")?
    }
    pub async fn close_collected(&self, id: &DocumentId) -> bool {
        let existed = self.admission.cancel(id);
        let removed = {
            self.state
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
    pub async fn shutdown(&self, timeout: std::time::Duration) -> IssueShutdown {
        self.close();
        let deadline = tokio::time::Instant::now() + timeout;
        loop {
            let report = {
                let mut state = self.state.lock().expect("issue registry");
                while let Some(result) = state.task.try_join_next() {
                    if let Err(error) = result
                        && state.failure.len() < MAX_JOBS
                    {
                        state.failure.push(Arc::new(error));
                    }
                }
                IssueShutdown {
                    unfinished_jobs: state.task.len(),
                    failed_jobs: state.failure.len(),
                    failures: Vec::new(),
                }
            };
            if report.unfinished_jobs == 0 || tokio::time::Instant::now() >= deadline {
                let state = self.state.lock().expect("issue registry");
                return IssueShutdown {
                    failures: state.failure.clone(),
                    ..report
                };
            }
            tokio::time::sleep(std::time::Duration::from_millis(5)).await;
        }
    }
    async fn analyze<Output: Send + 'static>(
        &self,
        admission: Option<Arc<DocumentAdmission>>,
        bytes: usize,
        work: impl FnOnce() -> Result<Output> + Send + 'static,
    ) -> Result<Output> {
        use forge_syntax::workers::{WorkBudget, WorkPriority};
        let (sender, receiver) = oneshot::channel();
        let ticket = self
            .analysis
            .submit(
                WorkPriority::Foreground,
                WorkBudget::new(
                    bytes,
                    Some(std::time::Instant::now() + std::time::Duration::from_secs(10)),
                ),
                move |budget| {
                    let result = (|| {
                        if let Some(owner) = &admission {
                            owner.check()?;
                        }
                        budget
                            .check()
                            .map_err(IssueDocumentError::AnalysisStopped)?;
                        let result = work()?;
                        if let Some(owner) = &admission {
                            owner.check()?;
                        }
                        budget
                            .check()
                            .map_err(IssueDocumentError::AnalysisStopped)?;
                        Ok(result)
                    })();
                    let _ = sender.send(result);
                },
            )
            .map_err(IssueDocumentError::from)?;
        let result = receiver
            .await
            .context("issue analysis ended without collection")?;
        ticket.completed().await;
        result
    }
    fn get(&self, id: &DocumentId) -> Result<Arc<IssueOwner>> {
        self.state
            .lock()
            .expect("issue registry")
            .document
            .get(id)
            .cloned()
            .context("unknown issue document")
    }
    fn admit_job(&self, _bytes: usize) -> Result<OwnedSemaphorePermit> {
        self.jobs
            .clone()
            .try_acquire_owned()
            .context("issue job admission is full")
    }
    fn spawn(&self, future: impl Future<Output = ()> + Send + 'static) -> Result<()> {
        let mut state = self.state.lock().expect("issue registry");
        ensure!(!state.closed, "issue service is closed");
        while let Some(result) = state.task.try_join_next() {
            if let Err(failure) = result
                && state.failure.len() < MAX_JOBS
            {
                state.failure.push(Arc::new(failure));
            }
        }
        state.task.spawn(future);
        Ok(())
    }
}
fn terminal_outcome(phase: &RecoveryPhase) -> Option<SaveOutcome> {
    match phase {
        RecoveryPhase::Confirmed { .. } | RecoveryPhase::UserLinked { .. } => {
            Some(SaveOutcome::Confirmed)
        }
        RecoveryPhase::Rejected { .. } | RecoveryPhase::UserClosedUnknown { .. } => {
            Some(SaveOutcome::Rejected)
        }
        _ => None,
    }
}

mod view;
