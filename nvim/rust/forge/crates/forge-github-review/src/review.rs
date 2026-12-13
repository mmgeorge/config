use anyhow::{Context, Result, ensure};
use std::borrow::Cow;
use std::collections::BTreeMap;

mod comment;
/// Host-owned local review drafts and their revision.
mod draft;
mod restore;
mod reviewer;
pub(crate) use comment::{CommentRequest, CommentSettlement, PreparedComment};
pub use comment::{ReviewCommentCommand, ReviewCommentSnapshot};
pub(crate) use draft::{
    DraftFields, DraftOwner, DraftWrite, OwnedDraftPatch, clear_submission_capture, draft_revision,
    stored_submission_operation,
};
pub use draft::{
    ReviewDraftApplyDelivery, ReviewDraftApplyOutcome, ReviewDraftComment, ReviewDraftOperation,
    ReviewDraftRevision, ReviewDraftState, ReviewSubmissionPhase, ReviewSubmissionState,
};
use forge_buffer::editable::EditAcknowledgement;
use forge_buffer::identity::{DocumentId, EditSequence, RegionId, RegionRevision};
use forge_git::identity::RepositoryPath;
use forge_github::pull_request::{
    PullRequestEdit, PullRequestOutcome, PullRequestResult, PullRequestTarget,
};
use forge_github::review_mutation::{
    DiffSide, ReviewEvent, ReviewMutation, ReviewSubmissionComment, ReviewSubmissionReply,
};
use serde::{Deserialize, Serialize};

use crate::comments::CommentStore;
use forge_buffer::edit::{
    EditBudget, EditLimits, EditStore, RegionEdit, SaveOutcome, SaveSubmission,
};

#[derive(Clone, Copy, Debug, Eq, PartialEq, Serialize, serde::Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum ReviewMode {
    Overview,
    Batched,
}

#[derive(Clone, Copy, Debug, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum ReviewVerdict {
    Approve,
    RequestChanges,
    Comment,
}

impl ReviewVerdict {
    pub(crate) fn event(self) -> ReviewEvent {
        match self {
            Self::Approve => ReviewEvent::Approve,
            Self::RequestChanges => ReviewEvent::RequestChanges,
            Self::Comment => ReviewEvent::Comment,
        }
    }
}

#[derive(Debug, Serialize, serde::Deserialize, Eq, PartialEq)]
pub struct ReviewField {
    pub region: RegionId,
    pub revision: RegionRevision,
    pub sequence: EditSequence,
    pub text: String,
    pub baseline: String,
    pub dirty: bool,
    pub uncertain: bool,
}

#[derive(Debug, Serialize, Eq, PartialEq)]
pub struct ReviewSnapshot {
    pub diff_view: forge_diff_view::view::DiffViewOptions,
    pub document: DocumentId,
    pub field: Vec<ReviewField>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub summary: Option<ReviewField>,
    pub saving: bool,
    pub uncertain: bool,
}

#[derive(Serialize, PartialEq)]
pub(crate) struct StoredReview<'a> {
    repo: String,
    number: u64,
    pr_fields: ReviewSnapshot,
    pr_pending: Vec<restore::PendingPrField>,
    pr_operation: Option<String>,
    native_comments: Vec<StoredComment>,
    batched: Option<StoredSummary>,
    review_progress_v2: Option<StoredProgress<'a>>,
    batched_operation: Option<String>,
    batched_capture: Option<Cow<'a, ReviewMutation>>,
}

#[derive(Serialize, PartialEq)]
struct StoredProgress<'a> {
    progress: Cow<'a, forge_diff_view::presentation::file_review::ReviewProgress>,
    comparison: Option<crate::service::ReviewComparisonIdentity>,
}

#[derive(Serialize, PartialEq)]
struct StoredSummary {
    mode: ReviewMode,
    summary: ReviewField,
    viewed_file: [String; 0],
}

#[derive(Serialize, Deserialize, PartialEq)]
#[serde(deny_unknown_fields)]
struct StoredComment {
    identity: crate::comments::CommentId,
    record: crate::comments::CommentRecord,
    field: ReviewCommentSnapshot,
    target: Option<forge_github::comment::CommentTarget>,
}

/// Owns PR fields, comment bodies, and one submitted mutation independently of physical buffer rows.
/// Local edits remain admissible during a save. A second save requires settlement of the first.
pub struct ReviewDocument {
    pub(crate) diff_view: forge_diff_view::view::DiffViewState,
    pub(crate) views: forge_buffer::view::DocumentViews,
    pub(crate) input:
        BTreeMap<forge_buffer::identity::ViewId, forge_buffer::identity::InputSequence>,
    pub(crate) projection_target:
        BTreeMap<forge_buffer::identity::TargetId, crate::service::thread_projection::ReviewTarget>,
    pub(crate) thread_loading: std::collections::BTreeSet<String>,
    pub(crate) projection_width: Option<forge_buffer::width::WidthProfile>,
    pub(crate) projection_comparison: Option<crate::service::ReviewComparisonIdentity>,
    pub(crate) file: BTreeMap<String, crate::service::file::RetainedFile>,
    pub(crate) file_loading: std::collections::BTreeSet<String>,
    pub(crate) commit_view: BTreeMap<String, crate::service::commit::RetainedCommit>,
    pub(crate) projection_link:
        BTreeMap<forge_buffer::identity::BlockId, Vec<forge_markdown::markdown::MarkdownLink>>,
    pub(crate) section_revision: u64,
    pub(crate) section:
        BTreeMap<crate::service::ReviewSectionKind, crate::service::ReviewSectionState>,
    pub(crate) projection: Option<forge_buffer::document::BufferDocument>,
    pub(crate) id: DocumentId,
    pub(crate) target: PullRequestTarget,
    pub(crate) mode: ReviewMode,
    pub(crate) viewed_file: forge_diff_view::presentation::file_review::ReviewProgress,
    pub(crate) viewed_comparison: Option<crate::service::ReviewComparisonIdentity>,
    edits: EditStore,
    reviewers_loaded: bool,
    pub comments: CommentStore,
    pending: Vec<SaveSubmission>,
    pub(crate) pending_operation: Option<String>,
    restored_uncertain_comment: std::collections::BTreeSet<crate::comments::CommentId>,
    saving: bool,
    pending_comment: Option<crate::comments::CommentSave>,
    comment_target: BTreeMap<crate::comments::CommentId, forge_github::comment::CommentTarget>,
    pub(crate) batched_operation: Option<String>,
    pub(crate) batched_capture: Option<ReviewMutation>,
    /// This host is dispatching the retained submission. Separate from the PR field `saving` flag.
    pub(crate) submission_running: bool,
    /// A submission outcome was closed as unknown. The next submission waits for a fresh PR head read.
    pub(crate) submission_fresh_required: bool,
    /// Revision of the stored authored draft as of this host's last durable read or write of it.
    pub(crate) authored_revision: Option<ReviewDraftRevision>,
    /// Authored review steps, stored beside the draft under their own key.
    pub(crate) walkthrough: Option<crate::service::walkthrough::ReviewWalkthrough>,
}

/// Validated submission capture, not yet written or committed.
pub(crate) struct PreparedSubmission {
    /// Operation identity recorded with the capture.
    pub(crate) operation_id: String,
    /// Exact review mutation GitHub receives.
    pub(crate) mutation: ReviewMutation,
    /// Highest edit sequence among captured bodies.
    pub(crate) sequence: u64,
    /// Summary text captured with the verdict.
    pub(crate) summary: String,
}

/// Reason a submission cannot be captured, reported before any write.
#[derive(Debug, Serialize)]
#[serde(tag = "reason", rename_all = "snake_case")]
pub enum ReviewSubmissionBlock {
    /// Draft inline comments target a commit other than the retained PR head.
    StaleAnchor {
        /// Drafts whose anchors are stale.
        comment: Vec<crate::comments::CommentId>,
    },
    /// The PR head must be read again after an outcome was closed as unknown.
    FreshObservationRequired,
    /// No draft inline comment or reply is saved.
    NoInlineDraft,
}

impl ReviewDocument {
    /// Capture the draft across asynchronous projection without borrowing the live document.
    pub(crate) fn capture_draft_state(&self) -> Result<StoredReview<'static>> {
        let draft = self.stored_review()?;
        Ok(StoredReview {
            repo: draft.repo,
            number: draft.number,
            pr_fields: draft.pr_fields,
            pr_pending: draft.pr_pending,
            pr_operation: draft.pr_operation,
            native_comments: draft.native_comments,
            batched: draft.batched,
            review_progress_v2: draft.review_progress_v2.map(|progress| StoredProgress {
                progress: Cow::Owned(progress.progress.into_owned()),
                comparison: progress.comparison,
            }),
            batched_operation: draft.batched_operation,
            batched_capture: draft
                .batched_capture
                .map(|capture| Cow::Owned(capture.into_owned())),
        })
    }

    /// Capture saved field baselines and pending operations before selecting a draft owner.
    pub(crate) fn stored_review(&self) -> Result<StoredReview<'_>> {
        let comments = self.stored_comment_entries()?;
        Ok(StoredReview {
            repo: self.target.repository.repository_name(),
            number: self.target.number,
            pr_fields: self.snapshot()?,
            pr_pending: self.pending_draft(),
            pr_operation: self.pending_operation.clone(),
            native_comments: comments,
            batched: self.batched_draft()?,
            review_progress_v2: self.has_batched_draft().then(|| StoredProgress {
                progress: Cow::Borrowed(&self.viewed_file),
                comparison: self.viewed_comparison.clone(),
            }),
            batched_operation: self.batched_operation.clone(),
            batched_capture: self.batched_capture.as_ref().map(Cow::Borrowed),
        })
    }

    /// Stored `native_comments` entries in the existing `{identity, record, field, target}` layout.
    /// Draft comments are stored with their saved text, so unsaved editor text never reaches disk.
    fn stored_comment_entries(&self) -> Result<Vec<StoredComment>> {
        self.comments
            .records()
            .map(|(identity, record)| {
                let mut field = self.comment_snapshot(identity)?;
                if self.comments.is_local_draft(identity) {
                    field.text = field.baseline.clone();
                    field.dirty = false;
                }
                Ok(StoredComment {
                    identity,
                    record: record.clone(),
                    field,
                    target: self.comment_target.get(&identity).cloned(),
                })
            })
            .collect()
    }

    /// Adopts validated remote text as the initial baseline without accepting client-owned baselines.
    pub fn open(
        id: DocumentId,
        target: PullRequestTarget,
        text: PullRequestEdit,
        budget: EditBudget,
    ) -> Result<Self> {
        target.validate()?;
        text.validate()?;
        let title = text.title.context("PR observation omitted title")?;
        let body = text.body.context("PR observation omitted body")?;
        let mut edits = EditStore::new(id.clone(), EditLimits::default(), budget)?;
        let comments = CommentStore::new(id.clone(), target.clone(), ReviewMode::Overview)?;
        edits.insert(RegionId("title".into()), RegionRevision(0), title)?;
        edits.insert(RegionId("body".into()), RegionRevision(0), body)?;
        Ok(Self {
            diff_view: forge_diff_view::view::DiffViewState::new(
                forge_diff_view::view::DiffCapabilities::Source,
                forge_diff::visibility::DiffVisibility::All,
            ),
            views: forge_buffer::view::DocumentViews::default(),
            input: BTreeMap::new(),
            projection_target: BTreeMap::new(),
            thread_loading: std::collections::BTreeSet::new(),
            projection_width: None,
            projection_comparison: None,
            file: BTreeMap::new(),
            file_loading: std::collections::BTreeSet::new(),
            commit_view: BTreeMap::new(),
            projection_link: BTreeMap::new(),
            section_revision: 0,
            section: BTreeMap::new(),
            projection: None,
            id,
            target,
            mode: ReviewMode::Overview,
            viewed_file: Default::default(),
            viewed_comparison: None,
            edits,
            reviewers_loaded: false,
            comments,
            pending: Vec::new(),
            pending_operation: None,
            restored_uncertain_comment: std::collections::BTreeSet::new(),
            saving: false,
            pending_comment: None,
            comment_target: BTreeMap::new(),
            batched_operation: None,
            batched_capture: None,
            submission_running: false,
            submission_fresh_required: false,
            authored_revision: None,
            walkthrough: None,
        })
    }

    /// Retains native text without requiring a layout acknowledgement. Title shape is checked at save.
    pub fn region_edit(&mut self, edit: RegionEdit) -> Result<EditAcknowledgement> {
        if self.comments.contains_region(&edit.region) {
            return self.comments.accept(&mut self.edits, edit);
        }
        Ok(self.edits.accept(edit)?)
    }

    /// Captures PR fields and published comment edits without projecting typing-time document
    /// patches. Draft comments and the review summary are saved only through draft operations.
    pub fn capture_draft(&mut self, capture: Vec<RegionEdit>) -> Result<()> {
        for edit in &capture {
            if self.comments.contains_region(&edit.region) {
                self.comments.validate_capture(&self.edits, &edit.region)?;
            }
            ensure!(
                edit.region.0 != "review_summary",
                "the review summary is saved through draft operations"
            );
            if matches!(edit.region.0.as_str(), "title" | "reviewers") {
                ensure!(
                    !edit.text.contains(['\n', '\r']),
                    "invalid PR single-line field"
                );
            }
        }
        self.comments.accept_capture(&mut self.edits, capture)?;
        Ok(())
    }

    /// Captures one dirty field group as a mutation while retaining unsubmitted fields.
    pub(crate) fn begin_save(
        &mut self,
        operation_id: String,
        reviewers: bool,
    ) -> Result<Option<ReviewMutation>> {
        ensure!(!self.saving, "review save is already running");
        ensure!(
            self.pending.is_empty()
                && self.pending_comment.is_none()
                && self.restored_uncertain_comment.is_empty(),
            "review save outcome requires reconciliation"
        );
        let (mutation, regions) = if reviewers {
            if !self.reviewers_loaded {
                return Ok(None);
            }
            let field = self.edits.snapshot(&RegionId("reviewers".into()))?;
            if !field.dirty {
                return Ok(None);
            }
            let mutation =
                reviewer::change(field.baseline, field.text, self.target.repository.owner())?;
            let Some(mutation) = mutation else {
                let text = field.text.to_owned();
                self.edits
                    .restore_confirmed_baseline(&RegionId("reviewers".into()), text)?;
                return Ok(None);
            };
            (mutation, vec![RegionId("reviewers".into())])
        } else {
            let title = self.edits.snapshot(&RegionId("title".into()))?;
            let body = self.edits.snapshot(&RegionId("body".into()))?;
            if !title.dirty && !body.dirty {
                return Ok(None);
            }
            let edit = PullRequestEdit {
                title: title.dirty.then(|| title.text.to_owned()),
                body: body.dirty.then(|| body.text.to_owned()),
            };
            edit.validate()?;
            (
                ReviewMutation::PullRequestEdit {
                    node_id: self.target.node_id.clone(),
                    title: edit.title,
                    body: edit.body,
                },
                vec![RegionId("title".into()), RegionId("body".into())],
            )
        };
        for region in regions {
            match self.edits.begin_save(&region) {
                Ok(Some(submission)) => self.pending.push(submission),
                Ok(None) => {}
                Err(error) => {
                    for submission in self.pending.drain(..) {
                        self.edits
                            .complete_save(&submission, SaveOutcome::Rejected)?;
                    }
                    return Err(error.into());
                }
            }
        }
        self.saving = true;
        self.pending_operation = Some(operation_id);
        Ok(Some(mutation))
    }

    /// Settles only captured fields. Delivery failure conservatively retains uncertainty.
    pub(crate) fn complete_save(&mut self, result: Option<&PullRequestResult>) -> Result<()> {
        if !self.saving {
            return Ok(());
        }
        let outcome = match result {
            Some(result)
                if result.outcome == PullRequestOutcome::Confirmed
                    && result.matches_submission == Some(true) =>
            {
                SaveOutcome::Confirmed
            }
            Some(result) if result.outcome == PullRequestOutcome::Rejected => SaveOutcome::Rejected,
            _ => SaveOutcome::Uncertain,
        };
        for submission in &self.pending {
            self.edits.complete_save(submission, outcome)?;
        }
        self.saving = false;
        if outcome != SaveOutcome::Uncertain {
            self.pending.clear();
            self.pending_operation = None;
        }
        Ok(())
    }

    /// Updates clean PR fields from a remote refresh while retaining local edits and pending saves.
    pub(crate) fn refresh_fields(&mut self, text: PullRequestEdit) -> Result<()> {
        text.validate()?;
        for (name, observed) in [("title", text.title), ("body", text.body)] {
            if let Some(observed) = observed {
                let region = RegionId(name.into());
                let field = self.edits.snapshot(&region)?;
                if !field.dirty
                    && !field.uncertain
                    && field.pending_saves == 0
                    && field.remote.is_none()
                {
                    let revision = field.revision;
                    self.edits.refresh(&region, revision, observed)?;
                }
            }
        }
        Ok(())
    }

    /// Applies a read-only observation to unresolved captures while preserving all current text.
    /// If byte admission fails, unreconciled captures remain available for another observation.
    pub(crate) fn reconcile(&mut self, observed: BTreeMap<String, String>) -> Result<()> {
        ensure!(!self.saving, "review save is still running");
        while let Some(submission) = self.pending.last() {
            let observed = observed
                .get(&submission.region().0)
                .context("PR observation omitted captured field")?;
            self.edits.reconcile_save(submission, observed.clone())?;
            self.pending.pop();
        }
        self.pending_operation = None;
        Ok(())
    }

    pub fn snapshot(&self) -> Result<ReviewSnapshot> {
        let mut field = Vec::with_capacity(3);
        let names = ["title", "body"]
            .into_iter()
            .chain(self.reviewers_loaded.then_some("reviewers"));
        for region in names.map(|name| RegionId(name.into())) {
            let state = self.edits.snapshot(&region)?;
            field.push(ReviewField {
                region,
                revision: state.revision,
                sequence: state.sequence,
                text: state.text.into(),
                baseline: state.baseline.into(),
                dirty: state.dirty,
                uncertain: state.uncertain,
            });
        }
        Ok(ReviewSnapshot {
            diff_view: self.diff_view.committed(),
            document: self.id.clone(),
            uncertain: !self.saving && (!self.pending.is_empty() || self.pending_comment.is_some()),
            field,
            summary: (self.mode == ReviewMode::Batched)
                .then(|| self.summary_field())
                .transpose()?,
            saving: self.saving,
        })
    }

    fn batched_draft(&self) -> Result<Option<StoredSummary>> {
        // The v106 summary reader requires an array here. Hunk progress belongs to its own key.
        self.has_batched_draft()
            .then(|| {
                let mut summary = self.summary_field()?;
                summary.text = summary.baseline.clone();
                summary.dirty = false;
                Ok(StoredSummary {
                    mode: ReviewMode::Batched,
                    summary,
                    viewed_file: [],
                })
            })
            .transpose()
    }

    fn has_batched_draft(&self) -> bool {
        self.edits.contains(&RegionId("review_summary".into()))
    }

    pub(crate) fn projected_viewed_progress(
        &self,
    ) -> Option<&forge_diff_view::presentation::file_review::ReviewProgress> {
        (self.mode == ReviewMode::Batched && self.viewed_comparison.as_ref() == self.comparison())
            .then_some(&self.viewed_file)
    }

    fn summary_field(&self) -> Result<ReviewField> {
        let state = self.edits.snapshot(&RegionId("review_summary".into()))?;
        Ok(ReviewField {
            region: RegionId("review_summary".into()),
            revision: state.revision,
            sequence: state.sequence,
            text: state.text.into(),
            baseline: state.baseline.into(),
            dirty: state.dirty,
            uncertain: state.uncertain,
        })
    }

    /// Show the review and report whether it needs an initial draft publication.
    pub(crate) fn begin_batched(&mut self) -> Result<bool> {
        ensure!(
            self.mode == ReviewMode::Overview,
            "review document is already batched"
        );
        if self.has_batched_draft() {
            self.mode = ReviewMode::Batched;
            return Ok(false);
        }
        ensure!(
            self.pending.is_empty() && self.pending_comment.is_none(),
            "review outcome requires reconciliation"
        );
        self.edits.insert(
            RegionId("review_summary".into()),
            RegionRevision(0),
            String::new(),
        )?;
        self.comments.set_mode(ReviewMode::Batched)?;
        self.mode = ReviewMode::Batched;
        Ok(true)
    }

    /// Validate the saved draft with the latest summary and build one immutable submission
    /// capture pinned to the retained PR head. It changes no state.
    pub(crate) fn prepare_submission(
        &self,
        operation_id: String,
        summary: String,
        verdict: ReviewVerdict,
    ) -> Result<std::result::Result<PreparedSubmission, ReviewSubmissionBlock>> {
        ensure!(
            self.mode == ReviewMode::Batched,
            "review submission requires batched mode"
        );
        ensure!(
            self.batched_operation.is_none() && !self.submission_running,
            "review outcome requires explicit recovery"
        );
        ensure!(
            self.pending_comment.is_none() && self.restored_uncertain_comment.is_empty(),
            "a published comment outcome requires recovery"
        );
        if self.submission_fresh_required {
            return Ok(Err(ReviewSubmissionBlock::FreshObservationRequired));
        }
        let head = self
            .comparison()
            .context("review submission has no retained PR head")?
            .head_commit
            .clone();
        let stale = self.comments.local_drafts_not_at(&head);
        if !stale.is_empty() {
            return Ok(Err(ReviewSubmissionBlock::StaleAnchor { comment: stale }));
        }
        let mut comment = Vec::new();
        let mut reply = Vec::new();
        let mut sequence = self.summary_field()?.sequence.0;
        for (identity, record) in self.comments.records() {
            if record.deleted || !self.comments.is_local_draft(identity) {
                continue;
            }
            let anchor = record.anchor.as_ref().expect("local drafts have anchors");
            let body = self.comments.body(&self.edits, identity)?;
            ensure!(
                !body.baseline.trim().is_empty(),
                "review draft comment body is empty"
            );
            sequence = sequence.max(body.sequence.0);
            if let Some(parent) = record.reply_to {
                let parent = self.comments.record(parent)?;
                ensure!(!parent.deleted, "review reply parent is unavailable");
                let remote = parent
                    .remote
                    .as_ref()
                    .context("review reply parent has no GitHub identity")?;
                reply.push(ReviewSubmissionReply {
                    parent_comment_id: remote.database_id,
                    body: body.baseline.into(),
                });
                continue;
            }
            let side = match anchor.side {
                crate::comments::CommentSide::Left => DiffSide::Left,
                crate::comments::CommentSide::Right => DiffSide::Right,
            };
            let start_line = (anchor.first_line != anchor.last_line)
                .then(|| u32::try_from(anchor.first_line))
                .transpose()?;
            comment.push(ReviewSubmissionComment {
                body: body.baseline.into(),
                path: anchor.path.clone(),
                line: u32::try_from(anchor.last_line)?,
                side,
                start_line,
                start_side: start_line.map(|_| side),
            });
        }
        if comment.is_empty() && reply.is_empty() {
            return Ok(Err(ReviewSubmissionBlock::NoInlineDraft));
        }
        let mutation = ReviewMutation::ReviewSubmit {
            body: summary.clone(),
            event: verdict.event(),
            pending_review_id: None,
            commit_id: Some(head),
            pending_comment: Some(Vec::new()),
            comment,
            reply,
        };
        Ok(Ok(PreparedSubmission {
            operation_id,
            mutation,
            sequence,
            summary,
        }))
    }

    /// Record a capture in memory after its write committed. The draft is frozen until settlement.
    pub(crate) fn commit_submission(&mut self, prepared: &PreparedSubmission) -> Result<()> {
        self.edits.restore_confirmed_baseline(
            &RegionId("review_summary".into()),
            prepared.summary.clone(),
        )?;
        self.batched_operation = Some(prepared.operation_id.clone());
        self.batched_capture = Some(prepared.mutation.clone());
        self.submission_running = true;
        Ok(())
    }

    /// Apply a submission outcome in memory. A confirmed outcome clears the summary and every
    /// draft comment, a proven rejection unlocks the intact draft, and an uncertain outcome keeps
    /// the capture frozen.
    pub(crate) fn settle_batched_submission(
        &mut self,
        confirmed: bool,
        terminal: bool,
    ) -> Result<()> {
        if confirmed {
            self.edits
                .replace_saved_text(&RegionId("review_summary".into()), String::new())?;
            self.comments.mark_local_inline_deleted()?;
        }
        if terminal {
            self.batched_operation = None;
            self.batched_capture = None;
        }
        self.submission_running = false;
        Ok(())
    }

    /// Clear the closed-unknown hold after the Overview section reads the PR head again.
    pub(crate) fn observe_fresh_head(&mut self) {
        self.submission_fresh_required = false;
    }

    pub(crate) fn set_viewed(
        &mut self,
        selection: &crate::service::ReviewSelection,
        viewed: bool,
    ) -> Result<()> {
        ensure!(
            self.mode == ReviewMode::Batched,
            "viewed state requires batched review mode"
        );
        let comparison = self.comparison().cloned();
        let mut progress = if comparison == self.viewed_comparison {
            self.viewed_file.clone()
        } else {
            Default::default()
        };
        match selection {
            crate::service::ReviewSelection::Path { path } => {
                RepositoryPath::new(path.as_bytes().to_vec())?;
                progress.apply(
                    &forge_buffer::change::ChangeScope {
                        file: path.clone(),
                        target: forge_buffer::change::ChangeTarget::File { total: None },
                    },
                    false,
                    viewed,
                );
            }
            crate::service::ReviewSelection::Blocks {
                revision,
                selected_blocks,
                visual,
            } => {
                let projection = self
                    .projection
                    .as_ref()
                    .context("PR presentation is unavailable")?;
                ensure!(
                    projection.revision() == *revision && self.projection_comparison == comparison,
                    "review selection expired"
                );
                use forge_diff_view::view::action::{BlockSelection, ReviewCommands};
                progress.execute(
                    BlockSelection {
                        document: projection,
                        blocks: selected_blocks,
                        visual: *visual,
                        boundary: "section:Files:Viewed:heading",
                    },
                    viewed,
                )?;
                for path in progress.partial_files().cloned().collect::<Vec<_>>() {
                    if let Some(file) = self.file.get(&path) {
                        progress.normalize(
                            &path,
                            file.diff
                                .hunks()
                                .iter()
                                .map(|h| h.old_lines.len() + h.new_lines.len())
                                .sum(),
                        );
                    }
                }
            }
        }
        self.viewed_file = progress;
        self.viewed_comparison = comparison;
        Ok(())
    }
}
