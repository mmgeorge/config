use {
  forge_rpc_macros::commands,
  crate::{
    error::{Context, Result, ensure},
    draft::DraftFields,
    jobs::JobOwner,
    review::ReviewFields,
  },
  forge_buffer::{
    identity::{BlockId, DocumentId, InputSequence, RegionId, ViewId},
    input::DocumentInput,
    width::WidthProfile,
  },
  forge_github::{
    pull_request::{PullRequestEdit, PullRequestOutcome, PullRequestResult, PullRequestTarget},
    model::GithubRepositoryId,
    recovery::{RecoveryOperation, RecoveryRecord, RecoveryResource},
    review_api::{ReviewPage, ReviewReadRequest, ReviewSection},
    review_mutation::{
      RecoveryResolution, ReviewCreationRequest, ReviewCreationResult, ReviewMutationRequest,
    },
    remote::GithubRemote,
  },
  std::{
    collections::BTreeMap,
    future::Future,
    path::PathBuf,
    sync::{
      Arc, Mutex,
      atomic::{AtomicBool, Ordering},
    },
    time::Duration,
  },
};

mod blocks;
mod comment;
mod commit;
mod document;
mod fields;
mod file;
mod file_view;
mod input;
mod snapshot;
mod submission;
pub(crate) use crate::review::file::ReviewDiffTiming;
pub use {crate::review::ReviewSelection, snapshot::PullRequestSnapshot};
use {
  crate::review::{
    ReviewCommentCommand, ReviewDraftRevision, ReviewVerdict,
    file::ReviewFileDiff,
    section::ReviewSectionTiming,
  },
  commit::CommitDiff,
  file::FileViewChange,
};
mod section;
mod walkthrough;
pub(crate) use crate::review::section::ReviewFileSource;
use {
  crate::review::{
    DraftOwner, DraftWrite, OwnedDraftPatch, ReviewDocument, ReviewDraftApplyOutcome,
    ReviewDraftOperation, ReviewDraftUpdate, ReviewMode, ReviewSnapshot, SaveGroup, draft_revision,
  },
  forge_buffer::edit::{EditBudget, RegionEdit},
  forge_github::service::{GithubService, RecoveryAcknowledged},
  serde::{Deserialize, Serialize},
  tokio::sync::{OwnedSemaphorePermit, Semaphore, oneshot},
};
pub use {
  crate::review::{
    section::{ReviewComparisonIdentity, ReviewSectionKind},
    walkthrough::{WalkthroughPresentation, WalkthroughSide},
  },
  comment::ReviewCommentResult,
  section::ReviewSectionRead,
  document::ReviewMaterialization,
  input::{ReviewActionResult, ReviewEditorOperation},
  walkthrough::{ReviewWalkthroughResult, WalkthroughPrompt},
};

const MAX_DOCUMENTS: usize = 64;

type SectionTimings = BTreeMap<String, ReviewSectionTiming>;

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
  /// One of `confirmed`, `rejected`, `outcome_unknown`, `settlement_failed`,
  /// `conflict`, or `blocked`. The draft stays locked after `outcome_unknown`
  /// and `settlement_failed`.
  pub outcome: &'static str,
  /// Diagnostic for a submission GitHub did not confirm or a failed local
  /// settlement.
  #[serde(skip_serializing_if = "Option::is_none")]
  pub message: Option<String>,
  /// Why the capture was refused before any write, when the outcome is
  /// `blocked`.
  #[serde(skip_serializing_if = "Option::is_none")]
  pub block: Option<crate::review::ReviewSubmissionBlock>,
  /// Committed draft after the attempt.
  pub draft: crate::review::ReviewDraftState,
}

/// One host's document registry. Remote work retains ownership after request or
/// buffer closure. All remote mutations and reconciliation use the shared
/// GithubService resource queue.
#[derive(Clone)]
pub struct ReviewService {
  repositories: Arc<forge_git::store::RepositoryStore>,
  diff: Arc<forge_diff::engine::DiffEngine>,
  syntax: Arc<forge_syntax::syntax::SourceAnalysis>,
  remote: Arc<dyn GithubRemote>,
  epoch: uuid::Uuid,
  state: Arc<Mutex<ServiceState>>,
  github: GithubService,
  budget: EditBudget,
  document_admission: Arc<Semaphore>,
  jobs: Arc<JobOwner>,
}

#[derive(Default)]
struct ServiceState {
  closed: bool,
  next_document: u64,
  document: BTreeMap<DocumentId, Arc<RetainedReview>>,
}

struct RetainedReview {
  workspace: PathBuf,
  document: Mutex<ReviewDocument>,
  /// Serialize draft edits and keep a failed batched-review start pending for
  /// retry.
  draft_write: tokio::sync::Mutex<bool>,
  section_render: tokio::sync::Mutex<()>,
  merge_base: tokio::sync::Mutex<Option<file::LocalMergeBase>>,
  initial_page: Mutex<BTreeMap<ReviewSectionKind, ReviewPage>>,
  remote_active: AtomicBool,
  _admission: OwnedSemaphorePermit,
}

impl RetainedReview {
  fn validate_directory(&self, directory: &std::path::Path) -> Result<()> {
    validate_workspace(directory)?;
    ensure!(self.workspace.as_path() == directory, "review workspace differs from its captured owner");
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
    crate::review::comment::abandon_save(&mut document);
    document.submission_running = false;
    self.owner.remote_active.store(false, Ordering::Release);
  }
}

#[commands]
impl ReviewService {
  /// Create a review service with the shared GitHub remote and local engines.
  pub fn new(
    github: GithubService,
    remote: Arc<dyn GithubRemote>,
    repositories: Arc<forge_git::store::RepositoryStore>,
    diff: Arc<forge_diff::engine::DiffEngine>,
    syntax: Arc<forge_syntax::syntax::SourceAnalysis>,
  ) -> Self {
    Self {
      repositories,
      diff,
      syntax,
      remote,
      epoch: uuid::Uuid::new_v4(),
      state: Arc::new(Mutex::new(ServiceState::default())),
      github,
      budget: EditBudget::default(),
      document_admission: Arc::new(Semaphore::new(MAX_DOCUMENTS)),
      jobs: Arc::new(JobOwner::new("review")),
    }
  }

  /// Open a pull request from a captured workspace and supplied or fetched fields.
  pub async fn open(
    &self,
    directory: PathBuf,
    repository: GithubRepositoryId,
    number: u64,
    initial: Option<PullRequestSnapshot>,
  ) -> Result<ReviewSnapshot> {
    validate_workspace(&directory)?;
    let (target, text, pages) = match initial {
      Some(snapshot) => snapshot::decode(repository, number, snapshot)?,
      None => self.fetch_initial(&directory, repository, number).await?,
    };
    self.open_review(directory, target, text, pages).await
  }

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
  /// Every call reloads the stored authored draft. A submission whose result
  /// was never saved, including one from before a host restart, locks it.
  pub async fn begin_batched(&self, id: &DocumentId) -> Result<BatchedReviewState> {
    let owner = self.owner(id)?;
    let mut batched_start_pending = owner.draft_write.lock().await;
    let (resource, patch) = {
      let mut document = owner.document.lock().expect("review document poisoned");
      if document.mode == ReviewMode::Overview && document.begin_batched()? {
        *batched_start_pending = true;
      }
      let patch = (*batched_start_pending)
        .then(|| crate::review::draft::owned_patch(&document, DraftOwner::Authored))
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
    crate::review::draft::adopt_authored_fields(&mut document, &stored)?;
    if !document.submission_running {
      document.submission_operation = submission.map(|capture| capture.operation_id);
    }
    Ok(BatchedReviewState {
      draft: crate::review::draft::draft_state(&document)?,
    })
  }

  /// Write one owner's fields of the review draft under the draft-file lock.
  async fn write_draft_patch(
    &self,
    resource: forge_github::recovery::RecoveryResource,
    patch: OwnedDraftPatch,
  ) -> Result<()> {
    self
      .github
      .review_draft_update(resource, move |fields| patch.apply(fields).map_err(Into::into))
      .await
      .map_err(Into::into)
  }

  /// Save the current fields and comments while the caller holds the draft
  /// write lock.
  async fn write_published_draft(
    &self,
    owner: &RetainedReview,
    resource: forge_github::recovery::RecoveryResource,
  ) -> Result<()> {
    let patch = crate::review::draft::owned_patch(
      &owner.document.lock().expect("review document poisoned"),
      DraftOwner::Published,
    )?;
    self.write_draft_patch(resource, patch).await
  }

  /// Persist the captured result before releasing its recovery record.
  async fn settle_draft_patch(
    &self,
    resource: forge_github::recovery::RecoveryResource,
    operation_id: String,
    patch: OwnedDraftPatch,
  ) -> Result<()> {
    self
      .github
      .recovery_settle_draft_update(resource, operation_id, move |fields| {
        patch.apply(fields).map_err(Into::into)
      })
      .await?;
    Ok(())
  }

  /// Save the summary, upsert a comment, or delete a draft comment locally.
  /// The stored revision is checked under the draft-file lock, and the
  /// in-memory draft changes only after the write succeeds. It makes no GitHub
  /// request.
  pub async fn apply_draft(
    &self,
    id: &DocumentId,
    revision: crate::review::ReviewDraftRevision,
    operation: crate::review::ReviewDraftOperation,
  ) -> Result<crate::review::ReviewDraftUpdate> {
    let owner = self.owner(id)?;
    let _draft_write = owner.draft_write.lock().await;
    self
      .write_draft_operation(&owner, revision, operation)
      .await
  }

  /// Check, write, and adopt one draft change while the caller holds the draft
  /// write lock.
  async fn write_draft_operation(
    &self,
    owner: &RetainedReview,
    revision: crate::review::ReviewDraftRevision,
    operation: crate::review::ReviewDraftOperation,
  ) -> Result<ReviewDraftUpdate> {
    let (edit, resource) = {
      let document = owner.document.lock().expect("review document poisoned");
      (
        crate::review::draft::capture_draft_edit(&document, revision, operation)?,
        pull_request_resource(&document.target),
      )
    };
    let written = self
      .github
      .review_draft_update(resource, move |fields| edit.write(fields).map_err(Into::into))
      .await?;
    let mut document = owner.document.lock().expect("review document poisoned");
    let (outcome, comment) = match written {
      DraftWrite::Saved(edit, revision) => (
        ReviewDraftApplyOutcome::Saved,
        crate::review::draft::apply_saved_draft_edit(&mut document, edit, revision)?,
      ),
      DraftWrite::Conflict(stored) => {
        crate::review::draft::adopt_authored_fields(&mut document, &stored)?;
        (ReviewDraftApplyOutcome::Conflict, None)
      },
    };
    Ok(ReviewDraftUpdate {
      outcome,
      draft: crate::review::draft::draft_state(&document)?,
      comment,
    })
  }

  /// Mark one file or its selected changes as viewed and save the review
  /// progress.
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
        crate::review::draft::owned_patch(&document, DraftOwner::Viewed)?,
      )
    };
    self.write_draft_patch(resource, patch).await
  }

  /// Supply refreshed header pages from the shared status lookup.
  fn retain_pr_snapshot(
    &self,
    id: &DocumentId,
    directory: &std::path::Path,
    snapshot: PullRequestSnapshot,
  ) -> Result<()> {
    let owner = self.owner(id)?;
    ensure!(
      owner.workspace.as_path() == directory,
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
    ensure!(snapshot_target.node_id == target.node_id, "review snapshot identity changed");
    owner
      .initial_page
      .lock()
      .expect("review initial page poisoned")
      .extend(page);
    Ok(())
  }

  async fn fetch_initial(
    &self,
    directory: &std::path::Path,
    repository: GithubRepositoryId,
    number: u64,
  ) -> Result<(PullRequestTarget, PullRequestEdit, BTreeMap<ReviewSectionKind, ReviewPage>)> {
    let read = |view| {
      self
        .github
        .review_page(directory.to_path_buf(), self.remote.clone(), ReviewReadRequest {
          repository: repository.clone(),
          number,
          view,
          cursor: None,
        })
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
    Ok((target, text, initial_page))
  }

  async fn open_review(
    &self,
    workspace: PathBuf,
    target: PullRequestTarget,
    text: PullRequestEdit,
    initial_page: BTreeMap<ReviewSectionKind, ReviewPage>,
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
        let resource = pull_request_resource(&target);
        let mut document = ReviewDocument::open(id.clone(), target, text, service.budget.clone())?;
        if service.github.recovery_configured()
          && let Some(draft) = service.github.review_draft(resource).await?
        {
          crate::review::restore::restore_pr_fields(&mut document, &draft)?;
          crate::review::comment::restore_comments(&mut document, &draft)?;
          crate::review::restore::restore_batched(&mut document, &draft)?;
          walkthrough::restore_walkthrough(&mut document, &draft);
          document.authored_revision = Some(draft_revision(&draft)?);
        }
        let snapshot = document.snapshot()?;
        let owner = Arc::new(RetainedReview {
          workspace,
          document: Mutex::new(document),
          draft_write: tokio::sync::Mutex::default(),
          section_render: tokio::sync::Mutex::new(()),
          merge_base: tokio::sync::Mutex::new(None),
          initial_page: Mutex::new(initial_page),
          remote_active: AtomicBool::new(false),
          _admission: admission,
        });
        let mut state = service.state.lock().expect("review registry poisoned");
        ensure!(!state.closed, "review service closed while opening document");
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

  /// Submit one captured header field when selected, or all dirty fields and
  /// reviewers in order. Admitted work continues if the caller goes away.
  /// Reject a scoped request unless its only edit matches the selected header
  /// field.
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
    }
    else {
      None
    };
    self
      .run_owned(id, move |service, owner| async move {
        let repository = {
          let mut document = owner.document.lock().expect("review document poisoned");
          if selected.is_none() {
            document.capture_draft(capture)?;
          }
          document.target.repository.clone()
        };
        let actor = service.remote.read_actor(repository).await?;
        if let Some(edit) = selected {
          return fields::save_fields(&service, &owner, SaveGroup::Field(edit), &actor).await;
        }
        crate::review::reviewer::validate_reviewers(
          &owner.document.lock().expect("review document poisoned"),
          &actor.login,
        )?;
        let fields = fields::save_fields(&service, &owner, SaveGroup::Header, &actor).await?;
        if fields.snapshot.uncertain
          || fields
            .remote
            .as_ref()
            .is_some_and(|result| result.outcome != PullRequestOutcome::Confirmed)
        {
          return Ok(fields);
        }
        let mut reviewers =
          fields::save_fields(&service, &owner, SaveGroup::Reviewers, &actor).await?;
        if reviewers.remote.is_none() {
          reviewers.remote = fields.remote;
        }
        Ok(reviewers)
      })
      .await
  }

  /// Observes an unresolved write without reposting it. Local edits remain
  /// available throughout.
  pub async fn reconcile(&self, id: &DocumentId) -> Result<ReviewSnapshot> {
    self.run_owned(id, fields::reconcile).await
  }

  /// Get bounded phase timings without section content.
  fn section_timings(&self, id: &DocumentId) -> Result<SectionTimings> {
    let owner = self.owner(id)?;
    let document = owner.document.lock().expect("review document poisoned");
    Ok(
      document
        .section
        .iter()
        .map(|(kind, state)| (format!("{kind:?}"), state.timing.clone()))
        .collect(),
    )
  }

  /// Load the header and report whether a previously loaded comparison changed.
  pub async fn header(
    &self,
    id: &DocumentId,
    directory: PathBuf,
  ) -> Result<bool> {
    let previous = self
      .owner(id)?
      .document
      .lock()
      .expect("review document poisoned")
      .comparison()
      .cloned();
    let (overview, reviewer) = tokio::join!(
      self.read_section(id, directory.clone(), ReviewSectionKind::Overview, None),
      self.read_section(id, directory, ReviewSectionKind::RequestedReviewers, None),
    );
    let overview = overview?;
    ensure!(
      overview.complete && overview.count == 1,
      "PR header requires one complete overview"
    );
    ensure!(reviewer?.complete, "PR header reviewer metadata is incomplete");
    Ok(previous.is_some() && overview.comparison != previous)
  }

  /// Load independent overview sections concurrently and retain each
  /// successful result.
  async fn load(
    &self,
    id: &DocumentId,
    directory: PathBuf,
  ) -> Vec<crate::error::GithubViewError> {
    let read = |section| self.read_section(id, directory.clone(), section, None);
    let (file, check, conversation, commit) = tokio::join!(
      read(ReviewSectionKind::Files),
      read(ReviewSectionKind::Checks),
      read(ReviewSectionKind::Conversation),
      read(ReviewSectionKind::Commits),
    );
    [file, check, conversation, commit]
      .into_iter()
      .filter_map(std::result::Result::err)
      .collect()
  }

  /// Fetch and publish one page for the document's captured workspace.
  pub async fn read_section(
    &self,
    id: &DocumentId,
    directory: PathBuf,
    section: ReviewSectionKind,
    cursor: Option<String>,
  ) -> Result<ReviewSectionRead> {
    let started = std::time::Instant::now();
    let owner = self.owner(id)?;
    owner.validate_directory(&directory)?;
    section::read_section(owner, started, self, directory, section, cursor).await
  }

  async fn read_file_more(&self, id: &DocumentId, path: String) -> Result<ReviewFileDiff> {
    file::change_file_view(self, id, path, FileViewChange::Continuation).await
  }

  /// Expand a PR file from the local objects for the published comparison.
  pub async fn read_file(
    &self,
    id: &DocumentId,
    directory: PathBuf,
    path: String,
  ) -> Result<ReviewFileDiff> {
    let owner = self.owner(id)?;
    owner.validate_directory(&directory)?;
    file::read_file(owner, self, directory, path).await
  }

  /// Expand a published commit from the checkout's local Git objects.
  pub async fn read_commit_diff(
    &self,
    id: &DocumentId,
    directory: PathBuf,
    commit: String,
    anchor: BlockId,
  ) -> Result<CommitDiff> {
    let owner = self.owner(id)?;
    owner.validate_directory(&directory)?;
    commit::read_commit_diff(owner, self, directory, commit, anchor).await
  }

  /// Render a width-specific review and publish it if the captured state still
  /// matches.
  pub async fn materialize(
    &self,
    id: &DocumentId,
    width: WidthProfile,
  ) -> Result<ReviewMaterialization> {
    let started = std::time::Instant::now();
    width.validate()?;
    document::materialize(started, self, id, width).await
  }

  pub async fn act(
    &self,
    input: DocumentInput,
    directory: std::path::PathBuf,
  ) -> Result<ReviewActionResult> {
    ensure!(
      matches!(
        input.action.as_str(),
        "activate"
          | "edit_message"
          | "open"
          | "browse"
          | "expand"
          | "toggle_visibility"
          | "toggle_presentation"
          | "toggle_context"
          | "source_expand"
          | "source_collapse"
      ) || input.action.starts_with("source_gap:")
        || forge_diff_view::view::DiffViewAction::from_command(&input.action).is_some(),
      "unsupported review input action"
    );
    let owner = self.owner(&input.document)?;
    owner.validate_directory(&directory)?;
    input::act(owner, self, input, directory).await
  }

  pub async fn view(
    &self,
    identity: &DocumentId,
    view: ViewId,
    width: WidthProfile,
  ) -> Result<Option<ReviewMaterialization>> {
    let owner = self.owner(identity)?;
    let width = {
      let mut document = owner.document.lock().expect("review document poisoned");
      let changed = document.views.open(view.clone(), width)?;
      document.input.entry(view).or_insert(InputSequence(0));
      if !changed {
        return Ok(None);
      }
      document
        .views
        .profile()
        .cloned()
        .context("review width owner is missing")?
    };
    self.materialize(identity, width).await.map(Some)
  }

  /// Get the prompt that asks a Harness session to author this pull request's
  /// walkthrough.
  ///
  /// The prompt names the comparison commits and the changed files the document
  /// has loaded. It fails until the overview and file list are available.
  pub fn walkthrough_prompt(
    &self,
    id: &DocumentId,
    directory: PathBuf,
  ) -> Result<WalkthroughPrompt> {
    let owner = self.owner(id)?;
    owner.validate_directory(&directory)?;
    walkthrough::walkthrough_prompt(owner, directory)
  }

  /// Validate authored walkthrough text, resolve its anchors, and store the
  /// result.
  ///
  /// Every problem in the text comes back in `diagnostic` and leaves the stored
  /// walkthrough unchanged, so the caller can ask the author to correct it.
  /// Resolving a symbol needs the file's source, so this reads each referenced
  /// file that is not yet loaded and returns the rows it publishes in `patch`,
  /// including when the text is rejected.
  pub async fn walkthrough_set(
    &self,
    id: &DocumentId,
    directory: PathBuf,
    head: String,
    text: String,
  ) -> Result<ReviewWalkthroughResult> {
    let owner = self.owner(id)?;
    owner.validate_directory(&directory)?;
    walkthrough::walkthrough_set(owner, self, id, directory, head, text).await
  }

  /// Publish the diff rows that show one walkthrough step.
  ///
  /// Reads the step's file when it is not loaded, then continues its diff until
  /// a row or heading inside the step's declaration is published or the file
  /// has no more rows.
  pub async fn walkthrough_reveal(
    &self,
    id: &DocumentId,
    directory: PathBuf,
    step: usize,
  ) -> Result<ReviewWalkthroughResult> {
    let owner = self.owner(id)?;
    owner.validate_directory(&directory)?;
    walkthrough::walkthrough_reveal(owner, self, id, directory, step).await
  }

  /// Submit the saved draft with the latest summary and a verdict. The summary
  /// is saved and the draft locked before anything is sent. The lock stays
  /// until GitHub's answer is saved.
  pub async fn submit_batched(
    &self,
    id: &DocumentId,
    revision: ReviewDraftRevision,
    summary: String,
    verdict: ReviewVerdict,
  ) -> Result<ReviewSubmissionResult> {
    self
      .run_owned(id, move |service, owner| {
        submission::submit_batched(service, owner, revision, summary, verdict)
      })
      .await
  }

  /// Unlock a draft whose submission has no saved result. `posted` is the
  /// user's answer. It decides only when the recovery record does not already
  /// show whether GitHub has the review.
  pub async fn recover_batched_submission(
    &self,
    id: &DocumentId,
    operation_id: String,
    posted: bool,
  ) -> Result<BatchedReviewState> {
    self
      .run_owned(id, move |service, owner| {
        submission::recover_batched_submission(service, owner, operation_id, posted)
      })
      .await
  }

  /// Load, edit, delete, or recover a published comment. Settlement writes
  /// replace only published draft fields, so saved review drafts survive.
  pub async fn comment(
    &self,
    id: &DocumentId,
    capture: Vec<forge_buffer::edit::RegionEdit>,
    command: ReviewCommentCommand,
  ) -> Result<ReviewCommentResult> {
    ensure!(
      capture.iter().all(|edit| &edit.document == id),
      "capture belongs to another review"
    );
    self
      .run_owned(id, move |service, owner| async move {
        let result = comment::apply_comment(&service, &owner, capture, command).await?;
        comment::publish_comment_result(&service, owner, result).await
      })
      .await
  }

  /// Removes the view's document. Admitted work keeps its owner until its
  /// remote result settles.
  pub fn close_document(&self, id: &DocumentId) -> Result<()> {
    self
      .state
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

  /// Retains unfinished work at the deadline instead of aborting remote writes
  /// or their settlement.
  pub async fn shutdown(&self, timeout: Duration) -> Result<()> {
    self.close();
    self.jobs.shutdown(timeout).await
  }

  #[command("github.review.document.comment")]
  async fn rpc_comment(&self, params: ReviewCommentParams) -> Result<ReviewCommentResult> {
    self.comment(&params.document, params.capture, params.command).await
  }

  #[command("github.review.document.view.set")]
  async fn rpc_view_set(&self, params: ReviewViewParams) -> Result<Option<ReviewMaterialization>> {
    self.view(&params.document, params.view, params.width).await
  }

  #[command("github.review.document.input.apply")]
  async fn rpc_input_apply(&self, params: ReviewInputParams) -> Result<ReviewActionResult> {
    self.act(params.input, params.directory).await
  }

  #[command("github.review.document.batch.begin")]
  async fn rpc_batch_begin(&self, params: ReviewDocumentParams) -> Result<BatchedReviewState> {
    self.begin_batched(&params.document).await
  }

  #[command("github.review.document.file.viewed.set")]
  async fn rpc_file_viewed_set(&self, params: ReviewSetViewedParams) -> Result<DraftSaved> {
    self.set_viewed(&params.document, params.selection, params.viewed).await?;
    Ok(DraftSaved { saved: true })
  }

  #[command("github.review.document.batch.submit")]
  async fn rpc_batch_submit(
    &self,
    params: ReviewBatchSubmitParams,
  ) -> Result<ReviewSubmissionResult> {
    self.submit_batched(&params.document, params.revision, params.summary, params.verdict)
      .await
  }

  #[command("github.review.document.batch.draft.apply")]
  async fn rpc_batch_draft_apply(&self, params: ReviewDraftApplyParams) -> Result<ReviewDraftUpdate> {
    self.apply_draft(&params.document, params.revision, params.draft).await
  }

  #[command("github.review.document.batch.recover")]
  async fn rpc_batch_recover(&self, params: ReviewBatchRecoverParams) -> Result<BatchedReviewState> {
    self.recover_batched_submission(&params.document, params.operation_id, params.posted).await
  }

  #[command("github.review.document.walkthrough.prompt")]
  async fn rpc_walkthrough_prompt(
    &self,
    params: ReviewWalkthroughPromptParams,
  ) -> Result<WalkthroughPrompt> {
    self.walkthrough_prompt(&params.document, params.directory)
  }

  #[command("github.review.document.walkthrough.set")]
  async fn rpc_walkthrough_set(
    &self,
    params: ReviewWalkthroughSetParams,
  ) -> Result<ReviewWalkthroughResult> {
    self.walkthrough_set(&params.document, params.directory, params.head, params.text).await
  }

  #[command("github.review.document.walkthrough.reveal")]
  async fn rpc_walkthrough_reveal(
    &self,
    params: ReviewWalkthroughRevealParams,
  ) -> Result<ReviewWalkthroughResult> {
    self.walkthrough_reveal(&params.document, params.directory, params.step).await
  }

  #[command("github.review.document.render")]
  async fn rpc_render(&self, params: ReviewRenderParams) -> Result<ReviewMaterialization> {
    if params.overview {
      self.show_overview(&params.document).await?;
    }
    self.materialize(&params.document, params.width).await
  }

  #[command("github.review.document.save")]
  async fn rpc_save(&self, params: ReviewSaveParams) -> Result<ReviewSaveResult> {
    self.save_capture(&params.document, params.capture, params.region).await
  }

  #[command("github.review.document.reconcile")]
  async fn rpc_reconcile(&self, params: ReviewDocumentParams) -> Result<ReviewSnapshot> {
    self.reconcile(&params.document).await
  }

  #[command("github.review.document.close")]
  async fn rpc_close(&self, params: ReviewDocumentParams) -> Result<ReviewClosed> {
    self.close_document(&params.document)?;
    Ok(ReviewClosed { closed: true })
  }

  #[command("github.review.document.open")]
  async fn rpc_open(&self, params: ReviewOpenParams) -> Result<ReviewSnapshot> {
    self.open(params.directory, params.repository, params.number, params.initial).await
  }

  #[command("github.review.document.header.load")]
  async fn rpc_header_load(&self, params: ReviewLoadParams) -> Result<ReviewHeader> {
    if let Some(initial) = params.initial {
      self.retain_pr_snapshot(&params.document, &params.directory, initial)?;
    }
    let comparison_changed = self
      .header(&params.document, params.directory)
      .await?;
    let timing = self.section_timings(&params.document)?;
    Ok(ReviewHeader { comparison_changed, timing })
  }

  #[command("github.review.document.load")]
  async fn rpc_load(&self, params: ReviewLoadParams) -> Result<ReviewLoad> {
    let diagnostic = self
      .load(&params.document, params.directory)
      .await
      .into_iter()
      .map(|error| error.to_string())
      .collect();
    let timing = self.section_timings(&params.document)?;
    Ok(ReviewLoad { diagnostic, timing })
  }

  #[command("github.review.document.section.get")]
  async fn rpc_section_get(&self, params: ReviewSectionParams) -> Result<ReviewSectionReply> {
    let section = self
      .read_section(
        &params.document,
        params.directory,
        params.section,
        params.cursor,
      )
      .await?;
    Ok(ReviewSectionReply { timing: section.timing })
  }

  #[command("github.pull_request.creation.prepare")]
  async fn pull_request_creation_prepare(
    &self,
    params: CreationPrepareParams,
  ) -> Result<PullRequestEdit> {
    Ok(PullRequestEdit::prepare(
      &self.repositories,
      params.directory,
      params.base_commit,
      params.head_commit,
    )
    .await?)
  }

  #[command("github.review.mutate")]
  async fn review_mutate(&self, params: ReviewMutateParams) -> Result<ReviewMutateResult> {
    let remote = self.remote.clone();
    let result = match params {
      ReviewMutateParams::Captured { request } => {
        ReviewMutateResult::Captured(self.github.review_mutation(remote, request).await?)
      },
      ReviewMutateParams::Creation { creation } => ReviewMutateResult::Creation(
        self.github.create_review_item::<ReviewFields>(remote, creation).await?,
      ),
    };
    Ok(result)
  }

  #[command("github.recovery.resolve")]
  async fn recovery_resolve(&self, params: RecoveryResolveParams) -> Result<RecoveryRecord> {
    let remote = self.remote.clone();
    let record = match params {
      RecoveryResolveParams::Captured { resource, operation_id, resolution } => {
        self.github
          .recovery_resolve(remote, resource, operation_id, resolution)
          .await?
      },
      RecoveryResolveParams::Creation { resource, operation_id, decision } => {
        let resolution = match decision {
          CreationDecision::Resolve(resolution) => Some(resolution),
          CreationDecision::Retry { resolution: SettlementAction::RetrySettlement } => None,
        };
        self
          .github
          .recover_review_creation::<ReviewFields>(remote, resource, operation_id, resolution)
          .await?
      },
    };
    Ok(record)
  }

  #[command("github.recovery.draft.settle")]
  async fn recovery_draft_settle(
    &self,
    params: RecoverySettleDraftParams,
  ) -> Result<RecoveryAcknowledged> {
    self
      .github
      .recovery_settle_draft(params.resource, params.operation_id, params.draft)
      .await?;
    Ok(RecoveryAcknowledged { acknowledged: true })
  }

  #[command("github.review.draft.get")]
  async fn review_draft_get(&self, params: ReviewDraftReadParams) -> Result<Option<DraftFields>> {
    Ok(self.github.review_draft::<ReviewFields>(params.resource).await?)
  }

  #[command("github.review.draft.save")]
  async fn review_draft_save(&self, params: ReviewDraftWriteParams) -> Result<DraftSaved> {
    self.github.review_draft_write(params.resource, params.draft).await?;
    Ok(DraftSaved { saved: true })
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

  /// Run one remote operation per document. The operation finishes and releases
  /// the document even if the caller goes away, and the document is free again
  /// before the caller gets the result.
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
    self
      .jobs
      .run(async move {
        let result = work.await;
        drop(guard);
        result
      })
      .await
  }
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ReviewCommentParams {
  document: DocumentId,
  command: ReviewCommentCommand,
  #[serde(default)]
  capture: Vec<RegionEdit>,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ReviewViewParams {
  document: DocumentId,
  view: ViewId,
  width: WidthProfile,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ReviewInputParams {
  input: DocumentInput,
  directory: PathBuf,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ReviewDocumentParams {
  document: DocumentId,
}

#[derive(Deserialize)]
struct ReviewSetViewedParams {
  document: DocumentId,
  #[serde(flatten)]
  selection: ReviewSelection,
  viewed: bool,
}

#[derive(Serialize)]
struct DraftSaved {
  saved: bool,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ReviewBatchSubmitParams {
  document: DocumentId,
  verdict: ReviewVerdict,
  /// Draft revision last shown in the editor.
  revision: ReviewDraftRevision,
  /// Latest summary text from the editor, saved or not.
  summary: String,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ReviewDraftApplyParams {
  document: DocumentId,
  /// Draft revision last shown in the editor.
  revision: ReviewDraftRevision,
  draft: ReviewDraftOperation,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ReviewBatchRecoverParams {
  document: DocumentId,
  operation_id: String,
  /// Whether the user found the review on GitHub.
  posted: bool,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ReviewWalkthroughPromptParams {
  document: DocumentId,
  directory: PathBuf,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ReviewWalkthroughSetParams {
  document: DocumentId,
  directory: PathBuf,
  head: String,
  text: String,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ReviewWalkthroughRevealParams {
  document: DocumentId,
  directory: PathBuf,
  step: usize,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ReviewRenderParams {
  document: DocumentId,
  width: WidthProfile,
  #[serde(default)]
  overview: bool,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ReviewSaveParams {
  document: DocumentId,
  region: Option<RegionId>,
  #[serde(default)]
  capture: Vec<RegionEdit>,
}

#[derive(Serialize)]
struct ReviewClosed {
  closed: bool,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ReviewOpenParams {
  initial: Option<PullRequestSnapshot>,
  directory: PathBuf,
  repository: GithubRepositoryId,
  number: u64,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ReviewLoadParams {
  document: DocumentId,
  directory: PathBuf,
  initial: Option<PullRequestSnapshot>,
}

#[derive(Serialize)]
struct ReviewHeader {
  comparison_changed: bool,
  timing: SectionTimings,
}

#[derive(Serialize)]
struct ReviewLoad {
  diagnostic: Vec<String>,
  timing: SectionTimings,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ReviewSectionParams {
  document: DocumentId,
  directory: PathBuf,
  section: ReviewSectionKind,
  cursor: Option<String>,
}

/// Durations for one section read. Its rows arrive with the next render.
#[derive(Serialize)]
struct ReviewSectionReply {
  timing: ReviewSectionTiming,
}

/// Checkout and commit pair captured in the creation form.
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct CreationPrepareParams {
  directory: PathBuf,
  base_commit: String,
  head_commit: String,
}

/// Require a distinct field for new intent. An incomplete capture must fail
/// decoding.
#[derive(Deserialize)]
#[serde(untagged, deny_unknown_fields)]
enum ReviewMutateParams {
  Captured { request: ReviewMutationRequest },
  Creation { creation: ReviewCreationRequest },
}

/// Resource whose review draft the editor requests.
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ReviewDraftReadParams {
  resource: RecoveryResource,
}

/// Recovery decision for a captured mutation or captured creation.
#[derive(Deserialize)]
#[serde(untagged, deny_unknown_fields)]
enum RecoveryResolveParams {
  Captured {
    resource: RecoveryResource,
    operation_id: String,
    resolution: RecoveryResolution,
  },
  Creation {
    resource: RecoveryResource,
    operation_id: String,
    decision: CreationDecision,
  },
}

/// Resolve a creation or retry settling an already confirmed result.
#[derive(Deserialize)]
#[serde(untagged, deny_unknown_fields)]
enum CreationDecision {
  Resolve(RecoveryResolution),
  Retry { resolution: SettlementAction },
}

/// Action for a creation with a pending local settlement.
#[derive(Deserialize)]
#[serde(rename_all = "snake_case")]
enum SettlementAction {
  RetrySettlement,
}

/// Recovered operation and its final draft contents.
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct RecoverySettleDraftParams {
  resource: RecoveryResource,
  operation_id: String,
  draft: DraftFields,
}

/// Editable review fields for one resource.
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ReviewDraftWriteParams {
  resource: RecoveryResource,
  draft: DraftFields,
}

/// Result of review mutation or creation in the original wire shape.
#[derive(Serialize)]
#[serde(untagged)]
enum ReviewMutateResult {
  Captured(RecoveryRecord),
  Creation(ReviewCreationResult),
}

fn pull_request_resource(target: &PullRequestTarget) -> forge_github::recovery::RecoveryResource {
  forge_github::recovery::RecoveryResource {
    repository: target.repository.clone(),
    kind: forge_github::recovery::RecoveryResourceKind::PullRequest,
    number: target.number,
  }
}
