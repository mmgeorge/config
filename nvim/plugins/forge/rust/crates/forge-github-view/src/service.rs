use std::collections::BTreeMap;
use std::future::Future;
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{Arc, Mutex};
use std::time::Duration;

use crate::ViewShutdown;
use crate::error::{Context, GithubViewError, Result, ensure};
use crate::jobs::JobOwner;
use forge_buffer::identity::{DocumentId, RegionId};
use forge_github::pull_request::{
    PullRequestEdit, PullRequestOutcome, PullRequestResult, PullRequestTarget,
};
use forge_github::recovery::RecoveryOperation;
use forge_github::remote::GithubRemote;

mod blocks;
mod comment;
mod commit;
mod document;
mod file;
mod file_view;
mod input;
mod snapshot;
mod submission;
pub use crate::review::ReviewSelection;
pub(crate) use crate::review::file::ReviewDiffTiming;
pub use snapshot::PullRequestSnapshot;
mod section;
mod walkthrough;
pub use crate::review::section::ReviewComparisonIdentity;
pub(crate) use crate::review::section::ReviewFileSource;
pub use crate::review::section::ReviewSectionKind;
pub use crate::review::walkthrough::WalkthroughPresentation;
pub use crate::review::walkthrough::WalkthroughSide;
pub use document::ReviewMaterialization;
use forge_github::service::GithubService;
pub use input::ReviewActionResult;
pub use input::ReviewEditorOperation;
use serde::Serialize;
use tokio::sync::{OwnedSemaphorePermit, Semaphore, oneshot};

use crate::review::{
    DraftOwner, DraftWrite, OwnedDraftPatch, ReviewDocument, ReviewDraftApplyOutcome,
    ReviewDraftUpdate, ReviewMode, ReviewSnapshot, SaveGroup, draft_revision,
};
use forge_buffer::edit::{EditBudget, RegionEdit};

const MAX_DOCUMENTS: usize = 64;

#[derive(Debug, Serialize)]
pub struct ReviewSaveResult {
    pub snapshot: ReviewSnapshot,
    pub remote: Option<PullRequestResult>,
}

#[derive(Debug, Serialize)]
pub struct BatchedReviewState {
    /// Committed local draft and any unsettled submission.
    pub draft: crate::review::ReviewDraftState,
}

#[derive(Debug, Serialize)]
pub struct ReviewSubmissionResult {
    /// One of `confirmed`, `rejected`, `outcome_unknown`, `settlement_failed`, `conflict`,
    /// or `blocked`. The draft stays locked after `outcome_unknown` and `settlement_failed`.
    pub outcome: &'static str,
    /// Diagnostic for a submission GitHub did not confirm or a failed local settlement.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub message: Option<String>,
    /// Why the capture was refused before any write, when the outcome is `blocked`.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub block: Option<crate::review::ReviewSubmissionBlock>,
    /// Committed draft after the attempt.
    pub draft: crate::review::ReviewDraftState,
}

/// One host's document registry. Remote work retains ownership after request or buffer closure.
/// All remote mutations and reconciliation use the shared GithubService resource queue.
#[derive(Clone)]
pub struct ReviewService {
    repositories: Arc<forge_git::store::RepositoryStore>,
    diff: Option<Arc<forge_diff::engine::DiffEngine>>,
    syntax: Option<Arc<forge_syntax::syntax::SourceAnalysis>>,
    analysis: Option<Arc<forge_syntax::workers::AnalysisPool>>,
    epoch: uuid::Uuid,
    state: Arc<Mutex<ServiceState>>,
    github: GithubService,
    budget: EditBudget,
    document_admission: Arc<Semaphore>,
    jobs: JobOwner,
}

#[derive(Default)]
struct ServiceState {
    closed: bool,
    next_document: u64,
    document: BTreeMap<DocumentId, Arc<RetainedReview>>,
}

enum ReviewSource {
    Captured {
        workspace: std::path::PathBuf,
        text: PullRequestEdit,
        pages: BTreeMap<ReviewSectionKind, forge_github::review_api::ReviewPage>,
    },
    Remote,
}

struct RetainedReview {
    workspace: Option<std::path::PathBuf>,
    document: Mutex<ReviewDocument>,
    /// Serialize draft edits and keep a failed batched-review start pending for retry.
    draft_write: tokio::sync::Mutex<bool>,
    section_render: tokio::sync::Mutex<()>,
    merge_base: tokio::sync::Mutex<Option<file::LocalMergeBase>>,
    remote: Arc<dyn GithubRemote>,
    initial_page: Mutex<BTreeMap<ReviewSectionKind, forge_github::review_api::ReviewPage>>,
    remote_active: AtomicBool,
    _admission: OwnedSemaphorePermit,
}

impl RetainedReview {
    fn validate_directory(&self, directory: &std::path::Path) -> Result<()> {
        if let Some(workspace) = &self.workspace {
            validate_workspace(directory)?;
            ensure!(
                workspace == directory,
                "review workspace differs from its captured owner"
            );
        }
        Ok(())
    }
}

fn validate_workspace(directory: &std::path::Path) -> Result<()> {
    let bytes = directory.as_os_str().as_encoded_bytes();
    ensure!(
        directory.is_absolute()
            && !bytes.contains(&0)
            && !directory
                .components()
                .any(|component| matches!(component, std::path::Component::ParentDir)),
        "review workspace must be an absolute captured path without parent traversal"
    );
    Ok(())
}

struct RemoteGuard {
    owner: Arc<RetainedReview>,
}

impl Drop for RemoteGuard {
    fn drop(&mut self) {
        let mut document = self
            .owner
            .document
            .lock()
            .unwrap_or_else(|poison| poison.into_inner());
        document.abandon_save();
        document.submission_running = false;
        self.owner.remote_active.store(false, Ordering::Release);
    }
}

impl ReviewService {
    /// Show PR Overview while retaining any review draft on its document.
    pub async fn show_overview(&self, id: &DocumentId) -> Result<()> {
        let owner = self.owner(id)?;
        let _draft_write = owner.draft_write.lock().await;
        owner
            .document
            .lock()
            .expect("review document poisoned")
            .mode = ReviewMode::Overview;
        Ok(())
    }

    /// Enter batched mode or get the current review when it is already open.
    /// Every call reloads the stored authored draft. A submission whose result was never saved,
    /// including one from before a host restart, locks it.
    pub async fn begin_batched(&self, id: &DocumentId) -> Result<BatchedReviewState> {
        let owner = self.owner(id)?;
        let mut batched_start_pending = owner.draft_write.lock().await;
        let (resource, patch) = {
            let mut document = owner.document.lock().expect("review document poisoned");
            if document.mode == ReviewMode::Overview && document.begin_batched()? {
                *batched_start_pending = true;
            }
            let patch = (*batched_start_pending)
                .then(|| document.owned_patch(DraftOwner::Authored))
                .transpose()?;
            (pull_request_resource(&document.target), patch)
        };
        let submission = self
            .github
            .recovery_inspect(resource.clone())
            .await?
            .map(|record| record.capture)
            .filter(|capture| capture.operation == RecoveryOperation::ReviewSubmit);
        let stored = self
            .github
            .review_draft_update(resource, move |fields| {
                if let Some(patch) = patch {
                    patch.apply(fields)?;
                }
                Ok(fields.clone())
            })
            .await?;
        *batched_start_pending = false;
        let mut document = owner.document.lock().expect("review document poisoned");
        document.adopt_authored_fields(&stored)?;
        if !document.submission_running {
            document.submission_operation = submission.map(|capture| capture.operation_id);
        }
        Ok(BatchedReviewState {
            draft: document.draft_state()?,
        })
    }

    /// Write one owner's fields of the review draft under the draft-file lock.
    async fn write_draft_patch(
        &self,
        resource: forge_github::recovery::RecoveryResource,
        patch: OwnedDraftPatch,
    ) -> Result<()> {
        self.github
            .review_draft_update(resource, move |fields| {
                patch.apply(fields).map_err(Into::into)
            })
            .await
            .map_err(Into::into)
    }

    /// Save the current fields and comments while the caller holds the draft write lock.
    async fn write_published_draft(
        &self,
        owner: &RetainedReview,
        resource: forge_github::recovery::RecoveryResource,
    ) -> Result<()> {
        let patch = owner
            .document
            .lock()
            .expect("review document poisoned")
            .owned_patch(DraftOwner::Published)?;
        self.write_draft_patch(resource, patch).await
    }

    /// Persist the captured result before releasing its recovery record.
    async fn settle_draft_patch(
        &self,
        resource: forge_github::recovery::RecoveryResource,
        operation_id: String,
        patch: OwnedDraftPatch,
    ) -> Result<()> {
        self.github
            .recovery_settle_draft_update(resource, operation_id, move |fields| {
                patch.apply(fields).map_err(Into::into)
            })
            .await?;
        Ok(())
    }

    /// Save the summary, upsert a comment, or delete a draft comment locally.
    /// The stored revision is checked under the draft-file lock, and the in-memory draft changes
    /// only after the write succeeds. It makes no GitHub request.
    pub async fn apply_draft(
        &self,
        id: &DocumentId,
        revision: crate::review::ReviewDraftRevision,
        operation: crate::review::ReviewDraftOperation,
    ) -> Result<crate::review::ReviewDraftUpdate> {
        let owner = self.owner(id)?;
        let _draft_write = owner.draft_write.lock().await;
        self.write_draft_operation(&owner, revision, operation)
            .await
    }

    /// Check, write, and adopt one draft change while the caller holds the draft write lock.
    async fn write_draft_operation(
        &self,
        owner: &RetainedReview,
        revision: crate::review::ReviewDraftRevision,
        operation: crate::review::ReviewDraftOperation,
    ) -> Result<ReviewDraftUpdate> {
        let (edit, resource) = {
            let document = owner.document.lock().expect("review document poisoned");
            (
                document.capture_draft_edit(revision, operation)?,
                pull_request_resource(&document.target),
            )
        };
        let written = self
            .github
            .review_draft_update(resource, move |fields| {
                edit.write(fields).map_err(Into::into)
            })
            .await?;
        let mut document = owner.document.lock().expect("review document poisoned");
        let (outcome, comment) = match written {
            DraftWrite::Saved(edit, revision) => (
                ReviewDraftApplyOutcome::Saved,
                document.apply_saved_draft_edit(edit, revision)?,
            ),
            DraftWrite::Conflict(stored) => {
                document.adopt_authored_fields(&stored)?;
                (ReviewDraftApplyOutcome::Conflict, None)
            }
        };
        Ok(ReviewDraftUpdate {
            outcome,
            draft: document.draft_state()?,
            comment,
        })
    }

    /// Mark one file or its selected changes as viewed and save the review progress.
    pub async fn set_viewed(
        &self,
        id: &DocumentId,
        selection: ReviewSelection,
        viewed: bool,
    ) -> Result<()> {
        let owner = self.owner(id)?;
        let _draft_write = owner.draft_write.lock().await;
        let (resource, patch) = {
            let mut document = owner.document.lock().expect("review document poisoned");
            document.set_viewed(&selection, viewed)?;
            (
                pull_request_resource(&document.target),
                document.owned_patch(DraftOwner::Viewed)?,
            )
        };
        self.write_draft_patch(resource, patch).await
    }

    pub fn new(github: GithubService) -> Self {
        Self {
            repositories: Arc::new(forge_git::store::RepositoryStore::default()),
            diff: None,
            syntax: None,
            analysis: None,
            epoch: uuid::Uuid::new_v4(),
            state: Arc::new(Mutex::new(ServiceState::default())),
            github,
            budget: EditBudget::default(),
            document_admission: Arc::new(Semaphore::new(MAX_DOCUMENTS)),
            jobs: JobOwner::new("review"),
        }
    }

    pub fn with_analysis(
        github: GithubService,
        analysis: Arc<forge_syntax::workers::AnalysisPool>,
    ) -> Self {
        let mut service = Self::new(github);
        service.analysis = Some(analysis);
        service
    }

    /// Create a review service with the host's repository, diff, and syntax services.
    pub fn with_engines(
        github: GithubService,
        repositories: Arc<forge_git::store::RepositoryStore>,
        diff: Arc<forge_diff::engine::DiffEngine>,
        syntax: Arc<forge_syntax::syntax::SourceAnalysis>,
    ) -> Self {
        let mut service = Self::with_analysis(github, syntax.pool());
        service.repositories = repositories;
        service.diff = Some(diff);
        service.syntax = Some(syntax);
        service
    }

    /// Opens a PR from a complete status lookup without repeating remote header reads.
    pub async fn open_pr_snapshot(
        &self,
        directory: std::path::PathBuf,
        remote: Arc<dyn GithubRemote>,
        repository: forge_github::model::GithubRepositoryId,
        number: u64,
        snapshot: PullRequestSnapshot,
    ) -> Result<ReviewSnapshot> {
        validate_workspace(&directory)?;
        let (target, text, page) = snapshot::decode(repository, number, snapshot)?;
        self.open_review(
            remote,
            target,
            ReviewSource::Captured {
                workspace: directory,
                text,
                pages: page,
            },
        )
        .await
    }

    /// Supplies refreshed header pages from the shared status lookup.
    pub fn retain_pr_snapshot(
        &self,
        id: &DocumentId,
        directory: &std::path::Path,
        snapshot: PullRequestSnapshot,
    ) -> Result<()> {
        let owner = self.owner(id)?;
        ensure!(
            owner.workspace.as_deref() == Some(directory),
            "review snapshot workspace changed"
        );
        let target = owner
            .document
            .lock()
            .expect("review document poisoned")
            .target
            .clone();
        let (snapshot_target, _, page) =
            snapshot::decode(target.repository.clone(), target.number, snapshot)?;
        ensure!(
            snapshot_target.node_id == target.node_id,
            "review snapshot identity changed"
        );
        owner
            .initial_page
            .lock()
            .expect("review initial page poisoned")
            .extend(page);
        Ok(())
    }

    /// Reads remote text before publishing a document. Failed or abandoned opens release admission.
    pub async fn open_repository_pr(
        &self,
        directory: std::path::PathBuf,
        remote: Arc<dyn GithubRemote>,
        repository: forge_github::model::GithubRepositoryId,
        number: u64,
    ) -> Result<ReviewSnapshot> {
        validate_workspace(&directory)?;
        use forge_github::review_api::{ReviewReadRequest, ReviewSection};
        let read = |view| {
            self.github.review_page(
                directory.clone(),
                remote.clone(),
                ReviewReadRequest {
                    repository: repository.clone(),
                    number,
                    view,
                    cursor: None,
                },
            )
        };
        let (overview, fields, reviewer) = tokio::join!(
            read(ReviewSection::Overview),
            read(ReviewSection::EditableFields),
            read(ReviewSection::RequestedReviewers),
        );
        let overview = overview?;
        let fields = fields?;
        let reviewer = reviewer?;
        ensure!(
            overview.complete && overview.records.len() == 1,
            "PR discovery omitted its complete summary"
        );
        let fields = fields.into_editable_fields()?;
        let target = PullRequestTarget {
            repository,
            number,
            node_id: fields.node_id,
        };
        let text = forge_github::pull_request::PullRequestEdit {
            title: fields.title,
            body: fields.body,
        };
        let initial_page = BTreeMap::from([
            (ReviewSectionKind::Overview, overview),
            (ReviewSectionKind::RequestedReviewers, reviewer),
        ]);
        self.open_review(
            remote,
            target,
            ReviewSource::Captured {
                workspace: directory,
                text,
                pages: initial_page,
            },
        )
        .await
    }

    pub async fn open_pr(
        &self,
        remote: Arc<dyn GithubRemote>,
        target: PullRequestTarget,
    ) -> Result<ReviewSnapshot> {
        self.open_review(remote, target, ReviewSource::Remote).await
    }

    async fn open_review(
        &self,
        remote: Arc<dyn GithubRemote>,
        target: PullRequestTarget,
        source: ReviewSource,
    ) -> Result<ReviewSnapshot> {
        target.validate()?;
        let admission = Arc::clone(&self.document_admission)
            .try_acquire_owned()
            .context("review document admission is full")?;
        let id = {
            let mut state = self.state.lock().expect("review registry poisoned");
            ensure!(!state.closed, "review service is closed");
            state.next_document = state
                .next_document
                .checked_add(1)
                .context("review document identity exhausted")?;
            DocumentId(format!("review-{}-{}", self.epoch, state.next_document))
        };
        let (sender, receiver) = oneshot::channel();
        let service = self.clone();
        self.jobs.spawn(async move {
            let result = async {
                let (workspace, text, initial_page) = match source {
                    ReviewSource::Captured {
                        workspace,
                        text,
                        pages,
                    } => (Some(workspace), text, pages),
                    ReviewSource::Remote => {
                        let observation = service
                            .github
                            .reconcile_pull_request(remote.clone(), target.clone())
                            .await?;
                        (
                            None,
                            PullRequestEdit {
                                title: observation.title,
                                body: observation.body,
                            },
                            BTreeMap::new(),
                        )
                    }
                };
                let resource = forge_github::recovery::RecoveryResource {
                    repository: target.repository.clone(),
                    kind: forge_github::recovery::RecoveryResourceKind::PullRequest,
                    number: target.number,
                };
                let mut document =
                    ReviewDocument::open(id.clone(), target, text, service.budget.clone())?;
                if service.github.recovery_configured()
                    && let Some(draft) = service.github.review_draft(resource).await?
                {
                    document.restore_pr_fields(&draft)?;
                    document.restore_comments(&draft)?;
                    document.restore_batched(&draft)?;
                    document.restore_walkthrough(&draft);
                    document.authored_revision = Some(draft_revision(&draft)?);
                }
                let snapshot = document.snapshot()?;
                let owner = Arc::new(RetainedReview {
                    workspace,
                    document: Mutex::new(document),
                    draft_write: tokio::sync::Mutex::default(),
                    section_render: tokio::sync::Mutex::new(()),
                    merge_base: tokio::sync::Mutex::new(None),
                    remote,
                    initial_page: Mutex::new(initial_page),
                    remote_active: AtomicBool::new(false),
                    _admission: admission,
                });
                let mut state = service.state.lock().expect("review registry poisoned");
                ensure!(
                    !state.closed,
                    "review service closed while opening document"
                );
                if sender.is_closed() {
                    crate::error::bail!("review open receiver closed");
                }
                state.document.insert(id.clone(), owner);
                Ok(snapshot)
            }
            .await;
            if sender.send(result).is_err() {
                service
                    .state
                    .lock()
                    .expect("review registry poisoned")
                    .document
                    .remove(&id);
            }
        })?;
        receiver
            .await
            .context("review open ended without a result")?
    }

    pub fn snapshot(&self, id: &DocumentId) -> Result<ReviewSnapshot> {
        let owner = self.owner(id)?;
        owner
            .document
            .lock()
            .expect("review document poisoned")
            .snapshot()
    }

    /// Submit one captured header field when selected, or all dirty fields and reviewers in order.
    /// Admitted work continues if the caller goes away.
    /// Reject a scoped request unless its only edit matches the selected header field.
    pub async fn save_capture(
        &self,
        id: &DocumentId,
        mut capture: Vec<RegionEdit>,
        region: Option<RegionId>,
    ) -> Result<ReviewSaveResult> {
        ensure!(
            capture.iter().all(|edit| &edit.document == id),
            "capture belongs to another review"
        );
        let selected = if let Some(region) = region {
            ensure!(
                matches!(region.0.as_str(), "title" | "body" | "reviewers")
                    || crate::review::METADATA.contains(&region.0.as_str()),
                "expected an editable PR header field"
            );
            ensure!(
                matches!(capture.as_slice(), [edit] if edit.region == region),
                "expected exactly one capture for the selected PR field"
            );
            capture.pop()
        } else {
            None
        };
        self.run_owned(id, move |service, owner| async move {
            let repository = {
                let mut document = owner.document.lock().expect("review document poisoned");
                if selected.is_none() {
                    document.capture_draft(capture)?;
                }
                document.target.repository.clone()
            };
            let actor = owner.remote.read_actor(repository).await?;
            if let Some(edit) = selected {
                return service
                    .save_fields(&owner, SaveGroup::Field(edit), &actor)
                    .await;
            }
            owner
                .document
                .lock()
                .expect("review document poisoned")
                .validate_reviewers(&actor.login)?;
            let fields = service
                .save_fields(&owner, SaveGroup::Header, &actor)
                .await?;
            if fields.snapshot.uncertain
                || fields
                    .remote
                    .as_ref()
                    .is_some_and(|result| result.outcome != PullRequestOutcome::Confirmed)
            {
                return Ok(fields);
            }
            let mut reviewers = service
                .save_fields(&owner, SaveGroup::Reviewers, &actor)
                .await?;
            if reviewers.remote.is_none() {
                reviewers.remote = fields.remote;
            }
            Ok(reviewers)
        })
        .await
    }

    /// Saves one field group through the durable mutation queue before admitting another group.
    async fn save_fields(
        &self,
        owner: &RetainedReview,
        group: SaveGroup,
        actor: &forge_github::remote::RemoteActor,
    ) -> Result<ReviewSaveResult> {
        use forge_github::recovery::RecoveryPhase;
        use forge_github::review_mutation::{ReviewMutation, ReviewMutationRequest};
        let operation_id = uuid::Uuid::new_v4().to_string();
        let (resource, captured) = {
            let mut document = owner.document.lock().expect("review document poisoned");
            let sequence = match &group {
                SaveGroup::Field(edit) => edit.sequence.0,
                SaveGroup::Header | SaveGroup::Reviewers => document
                    .snapshot()?
                    .field
                    .iter()
                    .map(|field| field.sequence.0)
                    .max()
                    .unwrap_or(0),
            };
            let group = match group {
                SaveGroup::Field(edit) if edit.region.0 == "reviewers" => {
                    document.capture_draft(vec![edit])?;
                    SaveGroup::Reviewers
                }
                SaveGroup::Header | SaveGroup::Field(_) | SaveGroup::Reviewers => group,
            };
            if matches!(group, SaveGroup::Reviewers) {
                document.validate_reviewers(&actor.login)?;
            }
            (
                pull_request_resource(&document.target),
                document
                    .begin_save(operation_id.clone(), group)?
                    .map(|mutation| {
                        (
                            document.target.node_id.clone(),
                            mutation,
                            sequence,
                            document.submitted_fields(),
                        )
                    }),
            )
        };
        let Some((node_id, mutation, sequence, submitted)) = captured else {
            let _draft_write = owner.draft_write.lock().await;
            self.write_published_draft(owner, resource).await?;
            return Ok(ReviewSaveResult {
                snapshot: owner
                    .document
                    .lock()
                    .expect("review document poisoned")
                    .snapshot()?,
                remote: None,
            });
        };
        // Read live values before the durable write begins, so a conflict or missing metadata
        // refuses the save while the draft still names every edit.
        let validated = match &mutation {
            ReviewMutation::HeaderEdit { edit } => owner
                .remote
                .validate_header(resource.repository.clone(), resource.number, edit.clone())
                .await
                .map_err(forge_github::error::GithubError::from),
            _ => Ok(()),
        };
        let mut draft_writable = true;
        let ready = match validated {
            Ok(()) => {
                let _draft_write = owner.draft_write.lock().await;
                let written = self.write_published_draft(owner, resource.clone()).await;
                draft_writable = written.is_ok();
                written.map_err(forge_github::error::GithubError::from)
            }
            Err(failure) => Err(failure),
        };
        let dispatched = ready.is_ok();
        let outcome = match ready {
            Ok(()) => {
                self.github
                    .review_mutation(
                        owner.remote.clone(),
                        ReviewMutationRequest {
                            parent_node_id: Some(node_id),
                            resource: resource.clone(),
                            operation_id: operation_id.clone(),
                            actor_node_id: actor.node_id.clone(),
                            edit_sequence: Some(sequence),
                            draft_target: Some("pr:fields".into()),
                            mutation,
                        },
                    )
                    .await
            }
            Err(failure) => Err(failure),
        };
        let remote_result = match &outcome {
            Ok(record) => PullRequestResult::from_field_receipt(&record.state),
            Err(failure) => PullRequestResult {
                outcome: if !dispatched || failure.is_not_started() {
                    PullRequestOutcome::Rejected
                } else {
                    PullRequestOutcome::OutcomeUnknown
                },
                message: Some(failure.to_string()),
            },
        };
        let settled = async {
            let _draft_write = owner.draft_write.lock().await;
            let outcome = match outcome {
                Err(error) if remote_result.outcome == PullRequestOutcome::Rejected => {
                    let draft = {
                        let mut document = owner.document.lock().expect("review document poisoned");
                        document.complete_save(Some(&remote_result))?;
                        draft_writable
                            .then(|| document.owned_patch(DraftOwner::Published))
                            .transpose()?
                    };
                    if let Some(draft) = draft {
                        self.write_draft_patch(resource.clone(), draft)
                            .await
                            .map_err(|error| forge_github::service::not_started(error.into()))?;
                    }
                    return Err(forge_github::service::not_started(error).into());
                }
                outcome => outcome,
            };
            // GitHub can refuse a later step after applying an earlier one, such as removing a reviewer.
            // Retain the capture until reconciliation observes each field independently.
            if let Ok(record) = &outcome
                && matches!(record.state, RecoveryPhase::Rejected { .. })
                && !record.confirmed_steps.is_empty()
            {
                let mut document = owner.document.lock().expect("review document poisoned");
                document.complete_save(None)?;
                return Ok(ReviewSaveResult {
                    snapshot: document.snapshot()?,
                    remote: Some(remote_result),
                });
            }
            if let Ok(record) = &outcome
                && matches!(
                    record.state,
                    RecoveryPhase::Confirmed { .. } | RecoveryPhase::Rejected { .. }
                )
            {
                let mut snapshot = owner
                    .document
                    .lock()
                    .expect("review document poisoned")
                    .snapshot()?;
                if matches!(record.state, RecoveryPhase::Confirmed { .. }) {
                    for field in &mut snapshot.field {
                        let submitted = submitted.get(&field.region.0);
                        if let Some(submitted) = submitted {
                            field.baseline = submitted.clone();
                            field.dirty = field.text != *submitted;
                            field.uncertain = false;
                        }
                    }
                }
                snapshot.saving = false;
                snapshot.uncertain = false;
                let patch = OwnedDraftPatch::settled_fields(&resource, snapshot)?;
                self.settle_draft_patch(resource, operation_id, patch)
                    .await?;
            }
            let mut document = owner.document.lock().expect("review document poisoned");
            document.complete_save(Some(&remote_result))?;
            outcome?;
            Ok::<_, GithubViewError>(ReviewSaveResult {
                snapshot: document.snapshot()?,
                remote: Some(remote_result),
            })
        }
        .await;
        if settled.is_err() {
            let _ = owner
                .document
                .lock()
                .expect("review document poisoned")
                .complete_save(None);
        }
        settled
    }
    /// Observes an unresolved write without reposting it. Local edits remain available throughout.
    pub async fn reconcile(&self, id: &DocumentId) -> Result<ReviewSnapshot> {
        self.run_owned(id, move |service, owner| async move {
            let (target, operation_id, reviewers) = {
                let document = owner.document.lock().expect("review document poisoned");
                let snapshot = document.snapshot()?;
                ensure!(snapshot.uncertain, "review document has no uncertain save");
                if document.pending_operation.is_none()
                    && snapshot.field.iter().all(|field| !field.uncertain)
                {
                    return Ok(snapshot);
                }
                let submitted = document.submitted_fields();
                (
                    document.target.clone(),
                    document
                        .pending_operation
                        .clone()
                        .context("uncertain PR capture lacks operation identity")?,
                    submitted.contains_key("reviewers"),
                )
            };
            let resource = pull_request_resource(&target);
            let mut recovery = service
                .github
                .recovery_inspect(resource.clone())
                .await?
                .filter(|record| {
                    record.capture.operation
                        == if reviewers {
                            forge_github::recovery::RecoveryOperation::ReviewerSet
                        } else {
                            forge_github::recovery::RecoveryOperation::PullRequestEdit
                        }
                });
            ensure!(
                recovery
                    .as_ref()
                    .is_none_or(|record| record.capture.operation_id == operation_id),
                "PR recovery record belongs to another captured operation"
            );
            let remote_fields = if reviewers {
                let page = owner
                    .remote
                    .read_review(forge_github::review_api::ReviewReadRequest {
                        repository: resource.repository.clone(),
                        number: resource.number,
                        view: forge_github::review_api::ReviewSection::RequestedReviewers,
                        cursor: None,
                    })
                    .await?;
                let Some(forge_github::review_api::ReviewRecord::RequestedReviewers(record)) =
                    page.records.into_iter().next()
                else {
                    crate::error::bail!("requested reviewer observation is missing");
                };
                let detail = snapshot::reviewer_details(record)?;
                let reviewer_text = owner
                    .document
                    .lock()
                    .expect("review document poisoned")
                    .reconcile_reviewer_text(&detail)?;
                std::collections::BTreeMap::from([("reviewers".into(), reviewer_text)])
            } else {
                let values = owner
                    .remote
                    .read_header(
                        target.repository.clone(),
                        target.number,
                        Some(target.node_id.clone()),
                    )
                    .await?;
                owner
                    .document
                    .lock()
                    .expect("review document poisoned")
                    .reconcile_header_values(values)?
            };
            if let Some(record) = &recovery
                && matches!(
                    record.state,
                    forge_github::recovery::RecoveryPhase::DispatchPossible
                        | forge_github::recovery::RecoveryPhase::OutcomeUnknown { .. }
                )
            {
                recovery = Some(
                    service
                        .github
                        .recovery_resolve(
                            owner.remote.clone(),
                            resource.clone(),
                            record.capture.operation_id.clone(),
                            forge_github::review_mutation::RecoveryResolution::CloseUnknown,
                        )
                        .await?,
                );
            }
            let _draft_write = owner.draft_write.lock().await;
            let record = recovery.context("captured PR recovery record is unavailable")?;
            ensure!(
                record.state.is_terminal(),
                "captured PR operation has no verified terminal result"
            );
            let draft = owner
                .document
                .lock()
                .expect("review document poisoned")
                .reconciled_draft(
                    &remote_fields,
                    matches!(
                        record.state,
                        forge_github::recovery::RecoveryPhase::Confirmed { .. }
                            | forge_github::recovery::RecoveryPhase::UserLinked { .. }
                    ),
                )?;
            service
                .settle_draft_patch(resource, record.capture.operation_id, draft)
                .await?;
            let mut document = owner.document.lock().expect("review document poisoned");
            document.reconcile(remote_fields)?;
            document.snapshot()
        })
        .await
    }

    /// Removes the view's document. Admitted work keeps its owner until its remote result settles.
    pub fn close_document(&self, id: &DocumentId) -> Result<()> {
        self.state
            .lock()
            .expect("review registry poisoned")
            .document
            .remove(id)
            .context("unknown review document")?;
        Ok(())
    }

    pub fn close(&self) {
        let mut state = self.state.lock().expect("review registry poisoned");
        state.closed = true;
        state.document.clear();
        self.document_admission.close();
        self.jobs.close();
    }

    /// Retains unfinished work at the deadline instead of aborting remote writes or their settlement.
    pub async fn shutdown(&self, timeout: Duration) -> ViewShutdown {
        self.close();
        self.jobs.shutdown(timeout).await
    }

    fn owner(&self, id: &DocumentId) -> Result<Arc<RetainedReview>> {
        let state = self.state.lock().expect("review registry poisoned");
        ensure!(!state.closed, "review service is closed");
        state
            .document
            .get(id)
            .cloned()
            .context("unknown review document")
    }

    fn remote_guard(&self, id: &DocumentId) -> Result<RemoteGuard> {
        let owner = self.owner(id)?;
        ensure!(
            owner
                .remote_active
                .compare_exchange(false, true, Ordering::AcqRel, Ordering::Acquire)
                .is_ok(),
            "review remote operation is already running"
        );
        Ok(RemoteGuard { owner })
    }

    /// Run one remote operation per document. The operation finishes and releases the document
    /// even if the caller goes away, and the document is free again before the caller gets the result.
    async fn run_owned<Output, Work>(
        &self,
        id: &DocumentId,
        work: impl FnOnce(Self, Arc<RetainedReview>) -> Work,
    ) -> Result<Output>
    where
        Output: Send + 'static,
        Work: Future<Output = Result<Output>> + Send + 'static,
    {
        let guard = self.remote_guard(id)?;
        let work = work(self.clone(), guard.owner.clone());
        self.jobs
            .run(async move {
                let result = work.await;
                drop(guard);
                result
            })
            .await
    }
}

fn pull_request_resource(target: &PullRequestTarget) -> forge_github::recovery::RecoveryResource {
    forge_github::recovery::RecoveryResource {
        repository: target.repository.clone(),
        kind: forge_github::recovery::RecoveryResourceKind::PullRequest,
        number: target.number,
    }
}
