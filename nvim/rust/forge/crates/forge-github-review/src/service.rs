use std::collections::BTreeMap;
use std::future::Future;
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{Arc, Mutex};
use std::time::Duration;

use crate::error::{Context, Result, ReviewDocumentError, ensure};
use forge_buffer::identity::{DocumentId, RegionId};
use forge_github::comment::GithubCommentRemote;
use forge_github::pull_request::{
    DesiredPullRequestState, PullRequestLifecycle, PullRequestOperation, PullRequestOutcome,
    PullRequestRequest, PullRequestResult, PullRequestTarget,
};
use forge_github::remote::GithubRemote;

/// Capabilities retained by one review document for PR and comment operations.
pub trait ReviewRemote:
    GithubRemote
    + GithubCommentRemote
    + forge_github::review_mutation::GithubReviewWriteRemote
    + forge_github::review_api::GithubReviewRemote
{
}
impl<
    Remote: GithubRemote
        + GithubCommentRemote
        + forge_github::review_mutation::GithubReviewWriteRemote
        + forge_github::review_api::GithubReviewRemote,
> ReviewRemote for Remote
{
}

mod comment;
pub(crate) mod commit;
mod document;
pub(crate) mod file;
mod file_view;
mod input;
mod snapshot;
pub use snapshot::PullRequestSnapshot;
pub(crate) mod thread_projection;
pub use commit::CommitDiffDelivery;
pub use file::{ReviewDiffTiming, ReviewFileAnalysis, ReviewFileDelivery};
mod section;
mod thread;
pub(crate) mod walkthrough;
pub use comment::ReviewCommentResult;
pub use document::{ReviewEditResult, ReviewMaterialization, ReviewMaterializationTiming};
use forge_github::service::GithubService;
pub use input::{ReviewActionDelivery, ReviewActionEffect};
pub use section::{
    ReviewCommitPresentation, ReviewComparisonIdentity, ReviewFileSource, ReviewSectionItem,
    ReviewSectionKind, ReviewSectionState, ReviewSectionTiming,
};
use serde::Serialize;
pub use thread::{ReviewThread, ReviewThreadComment, ReviewThreadDelivery};
use tokio::sync::{OwnedSemaphorePermit, Semaphore, oneshot};
use tokio::task::JoinSet;
pub use walkthrough::{
    ReviewWalkthroughDelivery, WalkthroughPresentation, WalkthroughPrompt, WalkthroughSide,
    WalkthroughStep, WalkthroughStepPresentation,
};

use crate::review::{
    DraftOwner, DraftWrite, OwnedDraftPatch, ReviewDocument, ReviewDraftApplyDelivery,
    ReviewDraftApplyOutcome, ReviewMode, ReviewSnapshot, ReviewSubmissionPhase,
    ReviewSubmissionState, ReviewVerdict, SaveGroup, draft_revision, stored_submission_operation,
};
use forge_buffer::edit::{EditBudget, RegionEdit};

const MAX_DOCUMENTS: usize = 64;
const MAX_JOBS: usize = 32;

#[derive(Debug, Serialize)]
pub struct ReviewSaveResult {
    pub snapshot: ReviewSnapshot,
    pub remote: Option<PullRequestResult>,
}

#[derive(Clone, Copy, Debug, Serialize, Eq, PartialEq)]
pub struct ReviewLifecycle {
    pub state: PullRequestLifecycle,
    pub is_draft: bool,
}

impl ReviewLifecycle {
    pub fn label(self) -> &'static str {
        match (self.state, self.is_draft) {
            (PullRequestLifecycle::Closed, _) => "CLOSED",
            (PullRequestLifecycle::Open, true) => "DRAFT",
            (PullRequestLifecycle::Open, false) => "OPEN",
            (PullRequestLifecycle::Merged, _) => "MERGED",
        }
    }
}

#[derive(Debug, Serialize)]
pub struct ReviewLifecycleDelivery {
    pub lifecycle: Option<ReviewLifecycle>,
    pub recovery: Option<forge_github::recovery::RecoveryRecord>,
    pub fresh_required: bool,
}

#[derive(Debug, Serialize)]
pub struct ReviewBatchedDelivery {
    pub snapshot: ReviewSnapshot,
    pub mode: ReviewMode,
    pub viewed_file: Vec<String>,
    /// Committed local draft and any retained submission. Present in Review mode.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub draft: Option<crate::review::ReviewDraftState>,
}

#[derive(Debug, Serialize)]
pub struct ReviewBatchedSubmissionDelivery {
    pub snapshot: ReviewSnapshot,
    pub mode: ReviewMode,
    pub viewed_file: Vec<String>,
    /// One of `confirmed`, `rejected`, `closed_unknown`, `outcome_unknown`, `settlement_failed`,
    /// `conflict`, or `blocked`.
    pub outcome: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub operation_id: Option<String>,
    /// Diagnostic for a rejection, an unknown outcome, or a failed local settlement.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub message: Option<String>,
    /// Why the capture was refused before any write, when the outcome is `blocked`.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub block: Option<crate::review::ReviewSubmissionBlock>,
    /// Committed draft after the attempt.
    pub draft: crate::review::ReviewDraftState,
}

#[derive(Debug, Serialize)]
pub struct ReviewBatchedRecoveryDelivery {
    pub submission: ReviewBatchedSubmissionDelivery,
    pub fresh_required: bool,
}

/// Classified result of dispatching or recovering one submission capture.
struct SubmissionOutcome {
    /// Wire name: `confirmed`, `rejected`, `closed_unknown`, or `outcome_unknown`.
    name: &'static str,
    /// GitHub recorded the review, directly or through a verified link.
    confirmed: bool,
    /// The outcome is settled and the capture can leave the draft.
    terminal: bool,
    /// A durable journal record exists, so settlement acknowledges it after the draft write.
    journaled: bool,
    /// Diagnostic for a rejection or unknown outcome.
    message: Option<String>,
}

impl SubmissionOutcome {
    fn from_record(record: &forge_github::recovery::RecoveryRecord, journaled: bool) -> Self {
        use forge_github::recovery::RecoveryPhase;
        let (name, confirmed, terminal, message) = match &record.state {
            RecoveryPhase::Confirmed { .. } | RecoveryPhase::UserLinked { .. } => {
                ("confirmed", true, true, None)
            }
            RecoveryPhase::Rejected { diagnostic } => {
                ("rejected", false, true, Some(diagnostic.clone()))
            }
            RecoveryPhase::UserClosedUnknown { diagnostic } => {
                ("closed_unknown", false, true, Some(diagnostic.clone()))
            }
            RecoveryPhase::OutcomeUnknown { diagnostic } => {
                ("outcome_unknown", false, false, Some(diagnostic.clone()))
            }
            _ => ("outcome_unknown", false, false, None),
        };
        Self {
            name,
            confirmed,
            terminal,
            journaled,
            message,
        }
    }
}

fn journal_is_terminal(record: &forge_github::recovery::RecoveryRecord) -> bool {
    matches!(
        record.state,
        forge_github::recovery::RecoveryPhase::Confirmed { .. }
            | forge_github::recovery::RecoveryPhase::Rejected { .. }
            | forge_github::recovery::RecoveryPhase::UserLinked { .. }
            | forge_github::recovery::RecoveryPhase::UserClosedUnknown { .. }
    )
}

#[derive(Debug, Default)]
pub struct ReviewShutdown {
    pub unfinished_jobs: usize,
    pub failed_jobs: usize,
    /// Worker exit errors retained for the service owner after shutdown.
    pub failures: Vec<Arc<tokio::task::JoinError>>,
}

/// One host's document registry. Remote work retains ownership after request or buffer closure.
/// All remote mutations and reconciliation use the shared GithubService resource queue.
#[derive(Clone)]
pub struct ReviewService {
    repositories: Arc<forge_git::store::RepositoryStore>,
    diff: Option<Arc<forge_diff::engine::DiffEngine>>,
    syntax: Option<Arc<forge_syntax::syntax::SourceAnalysis>>,
    section_bytes: Arc<std::sync::atomic::AtomicUsize>,
    analysis: Option<Arc<forge_syntax::workers::AnalysisPool>>,
    epoch: uuid::Uuid,
    state: Arc<Mutex<ServiceState>>,
    github: GithubService,
    budget: EditBudget,
    document_admission: Arc<Semaphore>,
    job_admission: Arc<Semaphore>,
}

#[derive(Default)]
struct ServiceState {
    closed: bool,
    next_document: u64,
    document: BTreeMap<DocumentId, Arc<DocumentOwner>>,
    task: JoinSet<()>,
    failed_jobs: Vec<Arc<tokio::task::JoinError>>,
}

#[derive(Default)]
struct DocumentPublication {
    batched_start_pending: bool,
}

struct DocumentOwner {
    workspace: Option<std::path::PathBuf>,
    document: Mutex<ReviewDocument>,
    publication: tokio::sync::Mutex<DocumentPublication>,
    section_projection: tokio::sync::Mutex<()>,
    merge_base: tokio::sync::Mutex<Option<file::LocalMergeBase>>,
    remote: Arc<dyn ReviewRemote>,
    initial_page: Mutex<BTreeMap<ReviewSectionKind, forge_github::review_api::ReviewPage>>,
    remote_active: AtomicBool,
    _admission: OwnedSemaphorePermit,
}

impl DocumentOwner {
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
    owner: Arc<DocumentOwner>,
}

impl Drop for RemoteGuard {
    fn drop(&mut self) {
        let mut document = self
            .owner
            .document
            .lock()
            .unwrap_or_else(|poison| poison.into_inner());
        document.abandon_save();
        self.owner.remote_active.store(false, Ordering::Release);
    }
}

/// Capture either an explicit whole file or blocks in a specific published PR revision.
#[derive(serde::Deserialize)]
#[serde(untagged, deny_unknown_fields)]
pub enum ReviewSelection {
    Path {
        path: String,
    },
    Blocks {
        revision: forge_buffer::identity::DocumentRevision,
        selected_blocks: Vec<forge_buffer::identity::BlockId>,
        visual: bool,
    },
}

impl ReviewService {
    /// Show PR Overview while retaining any review draft on its document.
    pub async fn show_overview(&self, id: &DocumentId) -> Result<()> {
        let owner = self.owner(id)?;
        let _publication = owner.publication.lock().await;
        owner
            .document
            .lock()
            .expect("review document poisoned")
            .mode = ReviewMode::Overview;
        Ok(())
    }

    /// Enter batched mode or get the current review when it is already open.
    /// Every call reloads the stored authored draft, retries any pending local settlement of a
    /// terminal submission, and returns the committed draft with its submission state.
    pub async fn begin_batched(&self, id: &DocumentId) -> Result<ReviewBatchedDelivery> {
        let owner = self.owner(id)?;
        let resource = {
            let mut publication = owner.publication.lock().await;
            let (resource, patch) = {
                let mut document = owner.document.lock().expect("review document poisoned");
                if document.mode == ReviewMode::Overview && document.begin_batched()? {
                    publication.batched_start_pending = true;
                }
                let patch = publication
                    .batched_start_pending
                    .then(|| document.owned_patch(DraftOwner::Authored))
                    .transpose()?;
                (lifecycle_resource(&document.target), patch)
            };
            let stored = self
                .github
                .review_draft_update(resource.clone(), move |fields| {
                    if let Some(patch) = patch {
                        patch.apply(fields)?;
                    }
                    Ok(fields.clone())
                })
                .await?;
            publication.batched_start_pending = false;
            owner
                .document
                .lock()
                .expect("review document poisoned")
                .adopt_authored_fields(&stored)?;
            resource
        };
        self.resume_submission_settlement(&owner, resource.clone())
            .await?;
        let draft = self.draft_delivery(&owner, resource).await?;
        let document = owner.document.lock().expect("review document poisoned");
        Ok(ReviewBatchedDelivery {
            snapshot: document.snapshot()?,
            mode: document.mode,
            viewed_file: document.viewed_file.complete().cloned().collect(),
            draft: Some(draft),
        })
    }

    /// Write one owner's fields of the review draft under the draft-file lock.
    async fn write_owned(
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

    /// Save the summary, upsert a comment or reply, or delete a draft comment locally.
    /// The stored revision is checked under the draft-file lock, and the in-memory draft changes
    /// only after the write succeeds. It makes no GitHub request.
    pub async fn apply_draft(
        &self,
        id: &DocumentId,
        revision: crate::review::ReviewDraftRevision,
        operation: crate::review::ReviewDraftOperation,
    ) -> Result<crate::review::ReviewDraftApplyDelivery> {
        let owner = self.owner(id)?;
        let applied = {
            let _publication = owner.publication.lock().await;
            let (prepared, resource) = {
                let document = owner.document.lock().expect("review document poisoned");
                (
                    document.prepare_draft_operation(revision, operation)?,
                    lifecycle_resource(&document.target),
                )
            };
            let (written, stored, prepared) = self
                .github
                .review_draft_update(resource.clone(), move |fields| {
                    let written = prepared.write(fields)?;
                    Ok((written, fields.clone(), prepared))
                })
                .await?;
            let mut document = owner.document.lock().expect("review document poisoned");
            let (outcome, comment) = match written {
                DraftWrite::Saved(revision) => (
                    ReviewDraftApplyOutcome::Saved,
                    document.commit_draft_operation(prepared, revision)?,
                ),
                DraftWrite::Conflict => {
                    document.adopt_authored_fields(&stored)?;
                    (ReviewDraftApplyOutcome::Conflict, None)
                }
                DraftWrite::Frozen => {
                    document.adopt_authored_fields(&stored)?;
                    (ReviewDraftApplyOutcome::Frozen, None)
                }
            };
            drop(document);
            (resource, outcome, comment)
        };
        let (resource, outcome, comment) = applied;
        Ok(ReviewDraftApplyDelivery {
            outcome,
            draft: self.draft_delivery(&owner, resource).await?,
            comment,
        })
    }

    /// Committed draft with the submission phase derived from this host's dispatch state and the journal.
    async fn draft_delivery(
        &self,
        owner: &Arc<DocumentOwner>,
        resource: forge_github::recovery::RecoveryResource,
    ) -> Result<crate::review::ReviewDraftState> {
        let (operation, running) = {
            let document = owner.document.lock().expect("review document poisoned");
            (
                document.batched_operation.clone(),
                document.submission_running,
            )
        };
        let submission = match operation {
            None => None,
            Some(operation_id) => {
                let phase = if running {
                    ReviewSubmissionPhase::Running
                } else {
                    match self.github.recovery_inspect(resource).await? {
                        Some(record)
                            if record.capture.operation_id == operation_id
                                && journal_is_terminal(&record) =>
                        {
                            ReviewSubmissionPhase::SettlementPending
                        }
                        _ => ReviewSubmissionPhase::OutcomeUnknown,
                    }
                };
                Some(ReviewSubmissionState {
                    operation_id,
                    phase,
                })
            }
        };
        owner
            .document
            .lock()
            .expect("review document poisoned")
            .draft_state(submission)
    }

    /// Finish settlement left by an earlier attempt or process, using the durable journal.
    async fn resume_submission_settlement(
        &self,
        owner: &Arc<DocumentOwner>,
        resource: forge_github::recovery::RecoveryResource,
    ) -> Result<()> {
        let record = self.github.recovery_inspect(resource.clone()).await?;
        let (retained, running) = {
            let document = owner.document.lock().expect("review document poisoned");
            (
                document.batched_operation.clone(),
                document.submission_running,
            )
        };
        if running {
            return Ok(());
        }
        if let Some(retained) = retained.clone()
            && record
                .as_ref()
                .map(|record| record.capture.operation_id.as_str())
                != Some(retained.as_str())
        {
            return self
                .clear_orphaned_submission(owner, resource, retained)
                .await;
        }
        let Some(record) = record else {
            return Ok(());
        };
        if record.capture.operation != forge_github::recovery::RecoveryOperation::ReviewSubmit
            || record.capture.submitted.draft_target.as_deref() != Some("review:submission")
            || !journal_is_terminal(&record)
        {
            return Ok(());
        }
        let operation_id = record.capture.operation_id.clone();
        if retained.as_deref() == Some(operation_id.as_str()) {
            self.settle_submission(
                owner.clone(),
                resource,
                operation_id,
                SubmissionOutcome::from_record(&record, true),
            )
            .await?;
        } else if retained.is_none() {
            let settled = operation_id.clone();
            self.github
                .recovery_acknowledge_settled(resource, operation_id, move |fields| {
                    Ok(stored_submission_operation(fields)? != Some(settled.as_str()))
                })
                .await?;
        }
        Ok(())
    }

    /// Clear a stored submission capture that no journal record backs. The journal is created
    /// before dispatch and acknowledged only after the draft drops the capture, so a missing or
    /// different record means the operation was never dispatched or was already settled; without
    /// this, nothing could ever unfreeze the draft. Draft comments and the summary are kept.
    async fn clear_orphaned_submission(
        &self,
        owner: &Arc<DocumentOwner>,
        resource: forge_github::recovery::RecoveryResource,
        operation_id: String,
    ) -> Result<()> {
        let _publication = owner.publication.lock().await;
        let revision = self
            .github
            .review_draft_update(resource, move |fields| {
                if stored_submission_operation(fields)? == Some(operation_id.as_str()) {
                    crate::review::clear_submission_capture(fields)?;
                }
                draft_revision(fields).map_err(Into::into)
            })
            .await?;
        let mut document = owner.document.lock().expect("review document poisoned");
        document.settle_batched_submission(false, true)?;
        document.authored_revision = Some(revision);
        Ok(())
    }

    /// Apply a submission outcome to the stored draft, then to memory. The stored draft commits
    /// before the journal is acknowledged, so a failed local write is retried from the journal.
    async fn settle_submission(
        &self,
        owner: Arc<DocumentOwner>,
        resource: forge_github::recovery::RecoveryResource,
        operation_id: String,
        outcome: SubmissionOutcome,
    ) -> Result<ReviewBatchedSubmissionDelivery> {
        let failure = {
            let _publication = owner.publication.lock().await;
            if !outcome.terminal {
                owner
                    .document
                    .lock()
                    .expect("review document poisoned")
                    .submission_running = false;
                None
            } else {
                let patch = owner
                    .document
                    .lock()
                    .expect("review document poisoned")
                    .settled_authored_patch(outcome.confirmed)?;
                let slot = Arc::new(Mutex::new(None));
                let written_revision = Arc::clone(&slot);
                let apply = move |fields: &mut crate::review::DraftFields| {
                    patch.apply(fields)?;
                    *written_revision.lock().expect("settled revision poisoned") =
                        Some(draft_revision(fields)?);
                    Ok(())
                };
                let written = if outcome.journaled {
                    self.github
                        .recovery_settle_draft_update(
                            resource.clone(),
                            operation_id.clone(),
                            move |fields, _| apply(fields),
                        )
                        .await
                } else {
                    self.github
                        .review_draft_update(resource.clone(), apply)
                        .await
                }
                .map_err(ReviewDocumentError::from)
                .and_then(|()| {
                    slot.lock()
                        .expect("settled revision poisoned")
                        .take()
                        .context("settled draft revision is missing")
                });
                let mut document = owner.document.lock().expect("review document poisoned");
                match written {
                    Ok(revision) => {
                        document.settle_batched_submission(outcome.confirmed, true)?;
                        document.authored_revision = Some(revision);
                        if outcome.name == "closed_unknown" {
                            document.submission_fresh_required = true;
                        }
                        None
                    }
                    Err(failure) => {
                        document.submission_running = false;
                        Some(format!("{failure:#}"))
                    }
                }
            }
        };
        let (name, operation, message) = match (&failure, outcome.terminal) {
            (Some(failure), _) => (
                "settlement_failed",
                Some(operation_id),
                Some(failure.clone()),
            ),
            (None, false) => (outcome.name, Some(operation_id), outcome.message.clone()),
            (None, true) => (outcome.name, None, outcome.message.clone()),
        };
        self.submission_delivery(&owner, resource, name, operation, message, None)
            .await
    }

    /// Submission delivery built from the current document and committed draft.
    async fn submission_delivery(
        &self,
        owner: &Arc<DocumentOwner>,
        resource: forge_github::recovery::RecoveryResource,
        outcome: &str,
        operation_id: Option<String>,
        message: Option<String>,
        block: Option<crate::review::ReviewSubmissionBlock>,
    ) -> Result<ReviewBatchedSubmissionDelivery> {
        let draft = self.draft_delivery(owner, resource).await?;
        let document = owner.document.lock().expect("review document poisoned");
        Ok(ReviewBatchedSubmissionDelivery {
            snapshot: document.snapshot()?,
            mode: document.mode,
            viewed_file: document.viewed_file.complete().cloned().collect(),
            outcome: outcome.into(),
            operation_id,
            message,
            block,
            draft,
        })
    }

    pub async fn set_viewed(
        &self,
        id: &DocumentId,
        selection: ReviewSelection,
        viewed: bool,
    ) -> Result<ReviewBatchedDelivery> {
        let owner = self.owner(id)?;
        let _publication = owner.publication.lock().await;
        let (delivery, resource, patch) = {
            let mut document = owner.document.lock().expect("review document poisoned");
            document.set_viewed(&selection, viewed)?;
            let delivery = ReviewBatchedDelivery {
                snapshot: document.snapshot()?,
                mode: document.mode,
                viewed_file: document.viewed_file.complete().cloned().collect(),
                draft: document.draft_state_cached()?,
            };
            (
                delivery,
                lifecycle_resource(&document.target),
                document.owned_patch(DraftOwner::Viewed)?,
            )
        };
        self.write_owned(resource, patch).await?;
        Ok(delivery)
    }
    /// Submit the saved draft with the latest summary and a verdict. The capture is written under
    /// the draft-file lock before GitHub is contacted, and a blocked, conflicting, or failed capture
    /// makes no GitHub write.
    pub async fn submit_batched(
        &self,
        id: &DocumentId,
        revision: crate::review::ReviewDraftRevision,
        summary: String,
        verdict: ReviewVerdict,
    ) -> Result<ReviewBatchedSubmissionDelivery> {
        use forge_github::review_mutation::{ReviewMutationOutcome, ReviewMutationRequest};
        let job = Arc::clone(&self.job_admission)
            .try_acquire_owned()
            .context("review job admission is full")?;
        let guard = self.remote_guard(id)?;
        let service = self.clone();
        let (sender, receiver) = oneshot::channel();
        self.spawn(async move {
            let _job = job;
            let result = async {
                let operation_id = uuid::Uuid::new_v4().to_string();
                let captured = {
                    let _publication = guard.owner.publication.lock().await;
                    let (target, prepared) = {
                        let document = guard
                            .owner
                            .document
                            .lock()
                            .expect("review document poisoned");
                        (
                            document.target.clone(),
                            document.prepare_submission(operation_id.clone(), summary, verdict)?,
                        )
                    };
                    let resource = lifecycle_resource(&target);
                    let prepared = match prepared {
                        Ok(prepared) => prepared,
                        Err(block) => {
                            return service
                                .submission_delivery(
                                    &guard.owner,
                                    resource,
                                    "blocked",
                                    None,
                                    None,
                                    Some(block),
                                )
                                .await;
                        }
                    };
                    // The draft file is the only record: submission writes no journal or capture.
                    let expected = revision;
                    let current = service
                        .github
                        .review_draft_update(resource.clone(), move |fields| {
                            Ok(draft_revision(fields)? == expected)
                        })
                        .await?;
                    if !current {
                        return service
                            .submission_delivery(
                                &guard.owner,
                                resource,
                                "conflict",
                                None,
                                None,
                                None,
                            )
                            .await;
                    }
                    guard
                        .owner
                        .document
                        .lock()
                        .expect("review document poisoned")
                        .commit_submission(&prepared)?;
                    (target, resource, prepared)
                };
                let (target, resource, prepared) = captured;
                let mutation = prepared.mutation;
                let sequence = prepared.sequence;
                let outcome: Result<ReviewMutationOutcome> = async {
                    let actor = guard
                        .owner
                        .remote
                        .read_actor(target.repository.clone())
                        .await?;
                    let request = ReviewMutationRequest {
                        parent_node_id: Some(target.node_id.clone()),
                        resource: resource.clone(),
                        operation_id: operation_id.clone(),
                        actor_node_id: actor.node_id,
                        edit_sequence: Some(sequence),
                        draft_target: Some("review:submission".into()),
                        mutation,
                    };
                    request.validate()?;
                    guard
                        .owner
                        .remote
                        .validate_review_write(request.clone())
                        .await?;
                    Ok(guard.owner.remote.mutate_review(request).await)
                }
                .await;
                // Success clears the draft; any failure reports it and leaves the draft editable.
                let failed = |message: String| SubmissionOutcome {
                    name: "rejected",
                    confirmed: false,
                    terminal: true,
                    journaled: false,
                    message: Some(message),
                };
                let settled = match outcome {
                    Ok(ReviewMutationOutcome::Confirmed(_)) => SubmissionOutcome {
                        name: "confirmed",
                        confirmed: true,
                        terminal: true,
                        journaled: false,
                        message: None,
                    },
                    Ok(ReviewMutationOutcome::Rejected(failure))
                    | Ok(ReviewMutationOutcome::OutcomeUnknown(failure)) => {
                        failed(failure.to_string())
                    }
                    Err(error) => failed(format!("{error:#}")),
                };
                service
                    .settle_submission(guard.owner.clone(), resource, operation_id, settled)
                    .await
            }
            .await;
            drop(guard);
            let _ = sender.send(result);
        })?;
        receiver
            .await
            .context("review submission ended without a result")?
    }

    pub async fn recover_batched_submission(
        &self,
        id: &DocumentId,
        operation_id: String,
        resolution: forge_github::review_mutation::RecoveryResolution,
    ) -> Result<ReviewBatchedRecoveryDelivery> {
        use forge_github::recovery::RecoveryPhase;
        let owner = self.owner(id)?;
        let (target, expected_capture) = {
            let document = owner.document.lock().expect("review document poisoned");
            ensure!(
                document.batched_operation.as_deref() == Some(operation_id.as_str()),
                "review submission recovery does not match the captured operation"
            );
            (
                document.target.clone(),
                document
                    .batched_capture
                    .clone()
                    .context("review submission capture is unavailable")?,
            )
        };
        ensure!(
            matches!(
                expected_capture,
                forge_github::review_mutation::ReviewMutation::ReviewSubmit { .. }
            ),
            "review submission capture is invalid"
        );
        let resource = lifecycle_resource(&target);
        let retained = self.github.recovery_inspect(resource.clone()).await?;
        let has_retained = retained.is_some();
        let (confirmed, outcome, fresh_required) = if let Some(retained) = retained {
            ensure!(
                retained.capture.operation_id == operation_id
                    && retained.capture.operation
                        == forge_github::recovery::RecoveryOperation::ReviewSubmit
                    && retained.capture.submitted.draft_target.as_deref()
                        == Some("review:submission"),
                "review submission recovery belongs to another operation"
            );
            ensure!(
                retained.capture.submitted.mutation == expected_capture,
                "review submission recovery differs from the durable capture"
            );
            let record = self
                .github
                .recovery_resolve(
                    owner.remote.clone(),
                    resource.clone(),
                    operation_id.clone(),
                    resolution,
                )
                .await?;
            match record.state {
                RecoveryPhase::Confirmed { .. } | RecoveryPhase::UserLinked { .. } => {
                    (true, "confirmed", false)
                }
                RecoveryPhase::Rejected { .. } => (false, "rejected", false),
                RecoveryPhase::UserClosedUnknown { .. } => (false, "closed_unknown", true),
                _ => crate::error::bail!("review submission recovery remains unresolved"),
            }
        } else {
            ensure!(
                matches!(
                    resolution,
                    forge_github::review_mutation::RecoveryResolution::NotDispatched
                        | forge_github::review_mutation::RecoveryResolution::CloseUnknown
                ),
                "missing review submission journal requires an explicit rejected or close-unknown decision"
            );
            let closed = matches!(
                resolution,
                forge_github::review_mutation::RecoveryResolution::CloseUnknown
            );
            (
                false,
                if closed { "closed_unknown" } else { "rejected" },
                closed,
            )
        };
        let submission = self
            .settle_submission(
                owner,
                resource,
                operation_id,
                SubmissionOutcome {
                    name: outcome,
                    confirmed,
                    terminal: true,
                    journaled: has_retained,
                    message: None,
                },
            )
            .await?;
        Ok(ReviewBatchedRecoveryDelivery {
            submission,
            fresh_required,
        })
    }

    pub fn new(github: GithubService) -> Self {
        Self {
            repositories: Arc::new(forge_git::store::RepositoryStore::default()),
            diff: None,
            syntax: None,
            section_bytes: Arc::new(std::sync::atomic::AtomicUsize::new(0)),
            analysis: None,
            epoch: uuid::Uuid::new_v4(),
            state: Arc::new(Mutex::new(ServiceState::default())),
            github,
            budget: EditBudget::default(),
            document_admission: Arc::new(Semaphore::new(MAX_DOCUMENTS)),
            job_admission: Arc::new(Semaphore::new(MAX_JOBS)),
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
        let mut service = Self::with_analysis(github, diff.analysis_pool());
        service.repositories = repositories;
        service.diff = Some(diff);
        service.syntax = Some(syntax);
        service
    }

    /// Opens a PR from a complete status lookup without repeating remote header reads.
    pub async fn open_pr_snapshot(
        &self,
        directory: std::path::PathBuf,
        remote: Arc<dyn ReviewRemote>,
        repository: forge_github::model::GithubRepositoryId,
        number: u64,
        snapshot: PullRequestSnapshot,
    ) -> Result<ReviewSnapshot> {
        validate_workspace(&directory)?;
        let (target, text, page) = snapshot::decode(repository, number, snapshot)?;
        self.open_captured_pr(remote, target, Some(directory), Some((text, page)))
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
        let (observed, _, page) =
            snapshot::decode(target.repository.clone(), target.number, snapshot)?;
        ensure!(
            observed.node_id == target.node_id,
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
        remote: Arc<dyn ReviewRemote>,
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
        let observed = fields.into_editable_fields()?;
        let target = PullRequestTarget {
            repository,
            number,
            node_id: observed.node_id,
        };
        let text = forge_github::pull_request::PullRequestEdit {
            title: observed.title,
            body: observed.body,
        };
        let initial_page = BTreeMap::from([
            (ReviewSectionKind::Overview, overview),
            (ReviewSectionKind::RequestedReviewers, reviewer),
        ]);
        self.open_captured_pr(remote, target, Some(directory), Some((text, initial_page)))
            .await
    }

    pub async fn open_pr(
        &self,
        remote: Arc<dyn ReviewRemote>,
        target: PullRequestTarget,
    ) -> Result<ReviewSnapshot> {
        self.open_captured_pr(remote, target, None, None).await
    }

    pub async fn open_pr_in_directory(
        &self,
        directory: std::path::PathBuf,
        remote: Arc<dyn ReviewRemote>,
        target: PullRequestTarget,
    ) -> Result<ReviewSnapshot> {
        validate_workspace(&directory)?;
        self.open_captured_pr(remote, target, Some(directory), None)
            .await
    }

    async fn open_captured_pr(
        &self,
        remote: Arc<dyn ReviewRemote>,
        target: PullRequestTarget,
        workspace: Option<std::path::PathBuf>,
        initial: Option<(
            forge_github::pull_request::PullRequestEdit,
            BTreeMap<ReviewSectionKind, forge_github::review_api::ReviewPage>,
        )>,
    ) -> Result<ReviewSnapshot> {
        target.validate()?;
        let admission = Arc::clone(&self.document_admission)
            .try_acquire_owned()
            .context("review document admission is full")?;
        let job = Arc::clone(&self.job_admission)
            .try_acquire_owned()
            .context("review job admission is full")?;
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
        self.spawn(async move {
            let _job = job;
            let result = async {
                let (text, initial_page) = match initial {
                    Some(initial) => initial,
                    None => {
                        let observation = service
                            .github
                            .pull_request(
                                remote.clone(),
                                PullRequestRequest {
                                    target: target.clone(),
                                    request: PullRequestOperation::Reconcile,
                                },
                            )
                            .await?;
                        (
                            observation
                                .text
                                .context("PR reconciliation omitted field text")?,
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
                let owner = Arc::new(DocumentOwner {
                    workspace,
                    document: Mutex::new(document),
                    publication: tokio::sync::Mutex::default(),
                    section_projection: tokio::sync::Mutex::new(()),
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

    pub async fn region_edit(&self, edit: RegionEdit) -> Result<ReviewEditResult> {
        let owner = self.owner(&edit.document)?;
        let job = Arc::clone(&self.job_admission)
            .try_acquire_owned()
            .context("review edit admission is full")?;
        let service = self.clone();
        let (sender, receiver) = oneshot::channel();
        self.spawn(async move {
            let _job = job;
            let _publication = owner.publication.lock().await;
            let result = async {
                let (acknowledgement, target, patch) = {
                    let mut document = owner.document.lock().expect("review document poisoned");
                    let acknowledgement = document.projected_edit(edit)?;
                    (
                        acknowledgement,
                        document.target.clone(),
                        document.owned_patch(DraftOwner::Published)?,
                    )
                };
                service
                    .write_owned(lifecycle_resource(&target), patch)
                    .await?;
                Ok::<_, ReviewDocumentError>(acknowledgement)
            }
            .await;
            let _ = sender.send(result);
        })?;
        receiver
            .await
            .context("review edit publication ended without collection")?
    }

    pub fn snapshot(&self, id: &DocumentId) -> Result<ReviewSnapshot> {
        let owner = self.owner(id)?;
        owner
            .document
            .lock()
            .expect("review document poisoned")
            .snapshot()
    }

    /// Saves PR text and requested reviewers in order, retaining admitted work after receiver cancellation.
    pub async fn save(
        &self,
        id: &DocumentId,
        capture: Vec<RegionEdit>,
    ) -> Result<ReviewSaveResult> {
        self.save_capture(id, capture, None).await
    }

    /// Submit one captured header field when selected, or all dirty fields and reviewers.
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
        let job = Arc::clone(&self.job_admission)
            .try_acquire_owned()
            .context("review job admission is full")?;
        let guard = self.remote_guard(id)?;
        let service = self.clone();
        let (sender, receiver) = oneshot::channel();
        self.spawn(async move {
            let _job = job;
            let result = async {
                let repository = {
                    let mut document = guard
                        .owner
                        .document
                        .lock()
                        .expect("review document poisoned");
                    if selected.is_none() {
                        document.capture_draft(capture)?;
                    }
                    document.target.repository.clone()
                };
                let actor = guard.owner.remote.read_actor(repository).await?;
                if let Some(edit) = selected {
                    return service
                        .save_fields(&guard, SaveGroup::Field(edit), &actor)
                        .await;
                }
                guard
                    .owner
                    .document
                    .lock()
                    .expect("review document poisoned")
                    .validate_reviewers(&actor.login)?;
                let fields = service
                    .save_fields(&guard, SaveGroup::Header, &actor)
                    .await?;
                if fields.snapshot.uncertain
                    || fields.remote.as_ref().is_some_and(|result| !result.ok)
                {
                    return Ok(fields);
                }
                let mut reviewers = service
                    .save_fields(&guard, SaveGroup::Reviewers, &actor)
                    .await?;
                if reviewers.remote.is_none() {
                    reviewers.remote = fields.remote;
                }
                Ok(reviewers)
            }
            .await;
            drop(guard);
            let _ = sender.send(result);
        })?;
        receiver
            .await
            .context("review save sequence ended without a result")?
    }

    /// Saves one field group through the durable mutation queue before admitting another group.
    async fn save_fields(
        &self,
        guard: &RemoteGuard,
        group: SaveGroup,
        actor: &forge_github::remote::RemoteActor,
    ) -> Result<ReviewSaveResult> {
        use forge_github::recovery::RecoveryPhase;
        use forge_github::review_mutation::ReviewMutationRequest;
        let operation_id = uuid::Uuid::new_v4().to_string();
        let prepared = {
            let mut document = guard
                .owner
                .document
                .lock()
                .expect("review document poisoned");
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
            document
                .begin_save(operation_id.clone(), group)?
                .map(|mutation| {
                    (
                        document.target.clone(),
                        mutation,
                        sequence,
                        document.submitted_fields(),
                    )
                })
        };
        let Some((target, mutation, sequence, submitted)) = prepared else {
            let _publication = guard.owner.publication.lock().await;
            let (target, patch) = {
                let document = guard
                    .owner
                    .document
                    .lock()
                    .expect("review document poisoned");
                (
                    document.target.clone(),
                    document.owned_patch(DraftOwner::Published)?,
                )
            };
            self.write_owned(lifecycle_resource(&target), patch).await?;
            return Ok(ReviewSaveResult {
                snapshot: guard
                    .owner
                    .document
                    .lock()
                    .expect("review document poisoned")
                    .snapshot()?,
                remote: None,
            });
        };
        let service = self;
        let resource = forge_github::recovery::RecoveryResource {
            repository: target.repository.clone(),
            kind: forge_github::recovery::RecoveryResourceKind::PullRequest,
            number: target.number,
        };
        let mut dispatch_attempted = false;
        let mut draft_published = false;
        let metadata = matches!(
            &mutation,
            forge_github::review_mutation::ReviewMutation::HeaderEdit { .. }
        );
        let outcome = async {
            if let forge_github::review_mutation::ReviewMutation::HeaderEdit { edit } = &mutation {
                guard
                    .owner
                    .remote
                    .validate_header(target.repository.clone(), target.number, edit.clone())
                    .await
                    .map_err(forge_github::error::GithubError::from)?;
            }
            {
                let _publication = guard.owner.publication.lock().await;
                let patch = guard
                    .owner
                    .document
                    .lock()
                    .expect("review document poisoned")
                    .owned_patch(DraftOwner::Published)?;
                service.write_owned(resource.clone(), patch).await?;
                draft_published = true;
            }
            dispatch_attempted = true;
            service
                .github
                .review_mutation(
                    guard.owner.remote.clone(),
                    ReviewMutationRequest {
                        parent_node_id: Some(target.node_id.clone()),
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
        .await;
        let remote_result = match &outcome {
            Ok(record) => PullRequestResult::from_field_receipt(&record.state),
            Err(failure) => PullRequestResult {
                ok: false,
                outcome: if !dispatch_attempted || failure.is_not_started() {
                    PullRequestOutcome::Rejected
                } else {
                    PullRequestOutcome::OutcomeUnknown
                },
                state: None,
                is_draft: None,
                message: Some(failure.to_string()),
                matches_submission: None,
                text: None,
            },
        };
        let settled = async {
            let _publication = guard.owner.publication.lock().await;
            let outcome = match outcome {
                Err(error) if remote_result.outcome == PullRequestOutcome::Rejected => {
                    let draft = {
                        let mut document = guard
                            .owner
                            .document
                            .lock()
                            .expect("review document poisoned");
                        document.complete_save(Some(&remote_result))?;
                        draft_published
                            .then(|| document.owned_patch(DraftOwner::Published))
                            .transpose()?
                    };
                    if let Some(draft) = draft {
                        service
                            .write_owned(resource.clone(), draft)
                            .await
                            .map_err(|error| forge_github::service::not_started(error.into()))?;
                    }
                    return Err(forge_github::service::not_started(error).into());
                }
                outcome => outcome,
            };
            // A later lifecycle rejection can follow a confirmed metadata write.
            // Retain the capture until reconciliation observes each field independently.
            if metadata
                && let Ok(record) = &outcome
                && matches!(record.state, RecoveryPhase::Rejected { .. })
                && !record.confirmed_steps.is_empty()
            {
                let mut document = guard
                    .owner
                    .document
                    .lock()
                    .expect("review document poisoned");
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
                let mut snapshot = guard
                    .owner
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
                service
                    .github
                    .recovery_settle_draft_update(
                        resource.clone(),
                        operation_id,
                        move |fields, _| patch.apply(fields).map_err(Into::into),
                    )
                    .await?;
            }
            let mut document = guard
                .owner
                .document
                .lock()
                .expect("review document poisoned");
            document.complete_save(Some(&remote_result))?;
            outcome?;
            Ok::<_, ReviewDocumentError>(ReviewSaveResult {
                snapshot: document.snapshot()?,
                remote: Some(remote_result),
            })
        }
        .await;
        if settled.is_err() {
            let _ = guard
                .owner
                .document
                .lock()
                .expect("review document poisoned")
                .complete_save(None);
        }
        settled
    }
    /// Observes an unresolved write without reposting it. Local edits remain available throughout.
    pub async fn reconcile(&self, id: &DocumentId) -> Result<ReviewSnapshot> {
        let job = Arc::clone(&self.job_admission)
            .try_acquire_owned()
            .context("review job admission is full")?;
        let guard = self.remote_guard(id)?;
        let (target, operation_id, reviewers, metadata) = {
            let document = guard
                .owner
                .document
                .lock()
                .expect("review document poisoned");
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
                submitted
                    .keys()
                    .any(|name| crate::review::METADATA.contains(&name.as_str())),
            )
        };
        let service = self.clone();
        let (sender, receiver) = oneshot::channel();
        self.spawn(async move {
            let _job = job;
            let result = async {
                let resource = forge_github::recovery::RecoveryResource {
                    repository: target.repository.clone(),
                    kind: forge_github::recovery::RecoveryResourceKind::PullRequest,
                    number: target.number,
                };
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
                let observed = if reviewers {
                    let page = guard
                        .owner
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
                    let observed = guard
                        .owner
                        .document
                        .lock()
                        .expect("review document poisoned")
                        .observed_reviewers(&detail)?;
                    std::collections::BTreeMap::from([("reviewers".into(), observed)])
                } else if metadata {
                    let values = guard
                        .owner
                        .remote
                        .read_header(
                            target.repository.clone(),
                            target.number,
                            Some(target.node_id.clone()),
                        )
                        .await?;
                    guard
                        .owner
                        .document
                        .lock()
                        .expect("review document poisoned")
                        .observed_header(values)?
                } else {
                    let observation = service
                        .github
                        .pull_request(
                            guard.owner.remote.clone(),
                            PullRequestRequest {
                                target,
                                request: PullRequestOperation::Reconcile,
                            },
                        )
                        .await?;
                    let text = observation
                        .text
                        .context("PR reconciliation omitted field text")?;
                    [("title", text.title), ("body", text.body)]
                        .into_iter()
                        .filter_map(|(name, text)| text.map(|text| (name.into(), text)))
                        .collect()
                };
                if let Some(record) = &recovery
                    && matches!(
                        record.state,
                        forge_github::recovery::RecoveryPhase::DispatchPossible
                            | forge_github::recovery::RecoveryPhase::OutcomeUnknown { .. }
                    )
                {
                    let matches = guard
                        .owner
                        .document
                        .lock()
                        .expect("review document poisoned")
                        .submitted_fields()
                        .iter()
                        .all(|(region, text)| observed.get(region) == Some(text));
                    let resolution = if matches && !reviewers && !metadata {
                        forge_github::review_mutation::RecoveryResolution::Link {
                            remote_id: resource.number,
                        }
                    } else {
                        forge_github::review_mutation::RecoveryResolution::CloseUnknown
                    };
                    recovery = Some(
                        service
                            .github
                            .recovery_resolve(
                                guard.owner.remote.clone(),
                                resource.clone(),
                                record.capture.operation_id.clone(),
                                resolution,
                            )
                            .await?,
                    );
                }
                let _publication = guard.owner.publication.lock().await;
                let record = recovery.context("captured PR recovery record is unavailable")?;
                ensure!(
                    matches!(
                        record.state,
                        forge_github::recovery::RecoveryPhase::Confirmed { .. }
                            | forge_github::recovery::RecoveryPhase::Rejected { .. }
                            | forge_github::recovery::RecoveryPhase::UserLinked { .. }
                            | forge_github::recovery::RecoveryPhase::UserClosedUnknown { .. }
                    ),
                    "captured PR operation has no verified terminal result"
                );
                let draft = guard
                    .owner
                    .document
                    .lock()
                    .expect("review document poisoned")
                    .reconciled_draft(
                        &observed,
                        matches!(
                            record.state,
                            forge_github::recovery::RecoveryPhase::Confirmed { .. }
                                | forge_github::recovery::RecoveryPhase::UserLinked { .. }
                        ),
                    )?;
                service
                    .github
                    .recovery_settle_draft_update(
                        resource,
                        record.capture.operation_id,
                        move |fields, _| draft.apply(fields).map_err(Into::into),
                    )
                    .await?;
                let mut document = guard
                    .owner
                    .document
                    .lock()
                    .expect("review document poisoned");
                document.reconcile(observed)?;
                document.snapshot()
            }
            .await;
            drop(guard);
            let _ = sender.send(result);
        })?;
        receiver
            .await
            .context("review reconciliation ended without a result")?
    }

    /// Changes one retained pull request lifecycle through a durable mutation record.
    /// A nonterminal record blocks another transition until the caller resolves or reconciles it.
    pub async fn transition(
        &self,
        id: &DocumentId,
        desired: DesiredPullRequestState,
    ) -> Result<ReviewLifecycleDelivery> {
        use forge_github::recovery::RecoveryPhase;
        use forge_github::review_mutation::{ReviewMutation, ReviewMutationRequest};

        let job = Arc::clone(&self.job_admission)
            .try_acquire_owned()
            .context("review lifecycle admission is full")?;
        let guard = self.remote_guard(id)?;
        let target = {
            let document = guard
                .owner
                .document
                .lock()
                .expect("review document poisoned");
            ensure!(
                document.mode == ReviewMode::Overview,
                "change PR status in Overview"
            );
            document.target.clone()
        };
        let resource = lifecycle_resource(&target);
        if let Some(record) = self.github.recovery_inspect(resource.clone()).await? {
            ensure!(
                lifecycle_record_is_terminal(&record),
                "review lifecycle outcome requires explicit recovery"
            );
        }
        let service = self.clone();
        let (sender, receiver) = oneshot::channel();
        self.spawn(async move {
            let _job = job;
            let result = async {
                let operation_id = uuid::Uuid::new_v4().to_string();
                let actor = guard
                    .owner
                    .remote
                    .read_actor(target.repository.clone())
                    .await?;
                let record = service
                    .github
                    .review_mutation(
                        guard.owner.remote.clone(),
                        ReviewMutationRequest {
                            parent_node_id: Some(target.node_id.clone()),
                            resource: resource.clone(),
                            operation_id: operation_id.clone(),
                            actor_node_id: actor.node_id,
                            edit_sequence: None,
                            draft_target: None,
                            mutation: ReviewMutation::PullRequestTransition {
                                node_id: target.node_id.clone(),
                                desired,
                            },
                        },
                    )
                    .await?;
                let fresh_required =
                    matches!(record.state, RecoveryPhase::UserClosedUnknown { .. });
                let lifecycle = if lifecycle_record_is_terminal(&record) && !fresh_required {
                    let observed = service
                        .github
                        .pull_request(
                            guard.owner.remote.clone(),
                            PullRequestRequest {
                                target: target.clone(),
                                request: PullRequestOperation::Reconcile,
                            },
                        )
                        .await?;
                    let lifecycle = lifecycle_from_result(&observed)?;
                    service
                        .github
                        .recovery_acknowledge(resource.clone(), operation_id)
                        .await?;
                    lifecycle
                } else {
                    None
                };
                Ok(ReviewLifecycleDelivery {
                    lifecycle,
                    recovery: fresh_required.then_some(record),
                    fresh_required,
                })
            }
            .await;
            drop(guard);
            let _ = sender.send(result);
        })?;
        receiver
            .await
            .context("review lifecycle transition ended without a result")?
    }

    /// Re-reads remote lifecycle state and retires a terminal lifecycle record after that read.
    pub async fn lifecycle_reconcile(&self, id: &DocumentId) -> Result<ReviewLifecycleDelivery> {
        let job = Arc::clone(&self.job_admission)
            .try_acquire_owned()
            .context("review lifecycle reconciliation admission is full")?;
        let guard = self.remote_guard(id)?;
        let target = guard
            .owner
            .document
            .lock()
            .expect("review document poisoned")
            .target
            .clone();
        let resource = lifecycle_resource(&target);
        let service = self.clone();
        let (sender, receiver) = oneshot::channel();
        self.spawn(async move {
            let _job = job;
            let result = async {
                let recovery = service.github.recovery_inspect(resource.clone()).await?;
                if let Some(record) = &recovery {
                    ensure!(
                        lifecycle_record_is_terminal(record),
                        "review lifecycle outcome requires explicit recovery"
                    );
                }
                let observed = service
                    .github
                    .pull_request(
                        guard.owner.remote.clone(),
                        PullRequestRequest {
                            target,
                            request: PullRequestOperation::Reconcile,
                        },
                    )
                    .await?;
                let lifecycle = lifecycle_from_result(&observed)?;
                if let Some(record) = &recovery {
                    service
                        .github
                        .recovery_acknowledge(resource, record.capture.operation_id.clone())
                        .await?;
                }
                Ok(ReviewLifecycleDelivery {
                    lifecycle,
                    recovery: None,
                    fresh_required: false,
                })
            }
            .await;
            drop(guard);
            let _ = sender.send(result);
        })?;
        receiver
            .await
            .context("review lifecycle reconciliation ended without a result")?
    }

    /// Resolves a captured lifecycle record. Closing an unknown outcome requires a later read.
    pub async fn resolve_lifecycle(
        &self,
        id: &DocumentId,
        operation_id: String,
        resolution: forge_github::review_mutation::RecoveryResolution,
    ) -> Result<ReviewLifecycleDelivery> {
        use forge_github::recovery::RecoveryPhase;

        let owner = self.owner(id)?;
        let target = owner
            .document
            .lock()
            .expect("review document poisoned")
            .target
            .clone();
        let resource = lifecycle_resource(&target);
        let record = self
            .github
            .recovery_inspect(resource.clone())
            .await?
            .context("review lifecycle has no recovery record")?;
        ensure!(
            record.capture.operation_id == operation_id && lifecycle_record(&record),
            "review lifecycle recovery does not match the captured operation"
        );
        let close_unknown = matches!(
            resolution,
            forge_github::review_mutation::RecoveryResolution::CloseUnknown
        );
        let record = self
            .github
            .recovery_resolve(owner.remote.clone(), resource, operation_id, resolution)
            .await?;
        if close_unknown || matches!(record.state, RecoveryPhase::UserClosedUnknown { .. }) {
            return Ok(ReviewLifecycleDelivery {
                lifecycle: None,
                recovery: Some(record),
                fresh_required: true,
            });
        }
        self.lifecycle_reconcile(id).await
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
        self.job_admission.close();
    }

    /// Retains unfinished work at the deadline instead of aborting remote writes or their settlement.
    pub async fn shutdown(&self, timeout: Duration) -> ReviewShutdown {
        self.close();
        let deadline = tokio::time::Instant::now() + timeout;
        loop {
            let report = {
                let mut state = self.state.lock().expect("review registry poisoned");
                reap(&mut state);
                ReviewShutdown {
                    unfinished_jobs: state.task.len(),
                    failed_jobs: state.failed_jobs.len(),
                    failures: Vec::new(),
                }
            };
            if report.unfinished_jobs == 0 || tokio::time::Instant::now() >= deadline {
                let state = self.state.lock().expect("review registry poisoned");
                let failures = state.failed_jobs.clone();
                return ReviewShutdown {
                    failed_jobs: failures.len(),
                    failures,
                    ..report
                };
            }
            tokio::time::sleep(Duration::from_millis(5)).await;
        }
    }

    fn owner(&self, id: &DocumentId) -> Result<Arc<DocumentOwner>> {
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

    fn spawn(&self, work: impl Future<Output = ()> + Send + 'static) -> Result<()> {
        tokio::runtime::Handle::try_current()
            .context("review remote operation requires a Tokio executor")?;
        let mut state = self.state.lock().expect("review registry poisoned");
        ensure!(!state.closed, "review service is closed");
        reap(&mut state);
        ensure!(state.task.len() < MAX_JOBS, "review task admission is full");
        state.task.spawn(work);
        Ok(())
    }
}

fn lifecycle_resource(target: &PullRequestTarget) -> forge_github::recovery::RecoveryResource {
    forge_github::recovery::RecoveryResource {
        repository: target.repository.clone(),
        kind: forge_github::recovery::RecoveryResourceKind::PullRequest,
        number: target.number,
    }
}

fn lifecycle_record(record: &forge_github::recovery::RecoveryRecord) -> bool {
    record.capture.operation == forge_github::recovery::RecoveryOperation::PullRequestTransition
}

fn lifecycle_record_is_terminal(record: &forge_github::recovery::RecoveryRecord) -> bool {
    lifecycle_record(record)
        && matches!(
            record.state,
            forge_github::recovery::RecoveryPhase::Confirmed { .. }
                | forge_github::recovery::RecoveryPhase::Rejected { .. }
                | forge_github::recovery::RecoveryPhase::UserLinked { .. }
                | forge_github::recovery::RecoveryPhase::UserClosedUnknown { .. }
        )
}

fn lifecycle_from_result(result: &PullRequestResult) -> Result<Option<ReviewLifecycle>> {
    match (result.state, result.is_draft) {
        (Some(state), Some(is_draft)) => Ok(Some(ReviewLifecycle { state, is_draft })),
        (None, None) => Ok(None),
        _ => crate::error::bail!("review lifecycle observation is incomplete"),
    }
}

fn reap(state: &mut ServiceState) {
    while let Some(result) = state.task.try_join_next() {
        if let Err(failure) = result {
            state.failed_jobs.push(Arc::new(failure));
        }
    }
}
