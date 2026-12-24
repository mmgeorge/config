use crate::draft::DraftFields;
use crate::error::{Context, Result, ensure};
use std::borrow::Cow;
use std::collections::BTreeMap;

mod comment;
pub(crate) mod commit;
pub(crate) mod file;
pub(crate) mod section;
pub(crate) mod walkthrough;
/// Host-owned local review drafts and their revision.
mod draft;
mod restore;
mod reviewer;
pub(crate) use comment::{CommentRequest, CommentSettlement, PreparedComment};
pub use comment::{ReviewCommentCommand, ReviewCommentSnapshot};
pub(crate) use draft::{DraftOwner, DraftWrite, OwnedDraftPatch, draft_revision};
pub use draft::{
    ReviewDraftUpdate, ReviewDraftApplyOutcome, ReviewDraftComment, ReviewDraftOperation,
    ReviewDraftRevision, ReviewDraftState, ReviewFields, ReviewSubmissionPhase,
    ReviewSubmissionState, SavedReviewProgress, StoredSummary,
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

/// Fields supplied by the complete, identity-checked GitHub metadata read.
pub(crate) const METADATA: [&str; 5] = ["status", "assignees", "labels", "milestone", "base"];

/// Pair each canonical region with its remote display text for refresh and reconciliation.
pub(crate) fn header_rows(
    values: forge_github::header::HeaderValues,
) -> [(&'static str, String); 7] {
    [
        ("title", values.title),
        ("body", values.body),
        ("status", values.status),
        ("assignees", values.assignees),
        ("labels", values.labels),
        ("milestone", values.milestone),
        ("base", values.base),
    ]
}

#[derive(Clone, Copy, Debug, Eq, PartialEq, Serialize, serde::Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum ReviewMode {
    Overview,
    Batched,
}

/// Choose the fields that may enter a single remote mutation.
pub(crate) enum SaveGroup {
    Header,
    Reviewers,
    Field(RegionEdit),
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

#[derive(Clone, Debug, Serialize, serde::Deserialize, Eq, PartialEq)]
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
    comparison: Option<section::ReviewComparisonIdentity>,
}

#[derive(Clone, Debug, Serialize, Deserialize, PartialEq)]
#[serde(deny_unknown_fields)]
struct StoredComment {
    identity: crate::comments::CommentId,
    record: crate::comments::CommentRecord,
    field: ReviewCommentSnapshot,
    target: Option<forge_github::comment::CommentTarget>,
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

/// Identify the operation or destination attached to a rendered review target.
#[derive(Clone, Debug)]
pub(crate) enum ReviewTarget {
    DiffView {
        action: forge_diff_view::view::DiffViewAction,
    },
    SourceGap {
        path: String,
        commit: Option<String>,
    },
    SourceSection {
        path: String,
        identity: String,
    },
    CommitSource {
        commit: String,
        path: String,
        declaration: Option<String>,
    },
    Lifecycle {
        available: Vec<forge_github::pull_request::DesiredPullRequestState>,
    },
    FileMore {
        path: String,
    },
    FileDiff {
        path: String,
    },
    WorkspaceFile {
        path: String,
    },
    CommitMessage {
        oid: String,
    },
    CommitDiff {
        oid: String,
        anchor: forge_buffer::identity::BlockId,
    },
    InlineComment {
        anchor: crate::comments::CommentAnchor,
    },
    ConversationComment {
        node_id: String,
        database_id: u64,
    },
    ThreadComment {
        thread: String,
        comment: String,
        reply: bool,
    },
    ThreadMore {
        thread: String,
        cursor: String,
    },
    Browser {
        url: String,
    },
}

/// Owns PR fields, comment bodies, and one submitted mutation independently of physical buffer rows.
/// Local edits remain admissible during a save. A second save requires settlement of the first.
pub struct ReviewDocument {
    pub(crate) diff_view: forge_diff_view::view::DiffViewState,
    pub(crate) views: forge_buffer::view::DocumentViews,
    pub(crate) input:
        BTreeMap<forge_buffer::identity::ViewId, forge_buffer::identity::InputSequence>,
    pub(crate) rendered_targets:
        BTreeMap<forge_buffer::identity::TargetId, ReviewTarget>,
    pub(crate) thread_loading: std::collections::BTreeSet<String>,
    pub(crate) render_width: Option<forge_buffer::width::WidthProfile>,
    pub(crate) rendered_comparison: Option<section::ReviewComparisonIdentity>,
    pub(crate) file: BTreeMap<String, file::RetainedFile>,
    pub(crate) file_loading: std::collections::BTreeSet<String>,
    pub(crate) commit_view: BTreeMap<String, commit::RetainedCommit>,
    pub(crate) rendered_links:
        BTreeMap<forge_buffer::identity::BlockId, Vec<forge_markdown::markdown::MarkdownLink>>,
    pub(crate) section_revision: u64,
    pub(crate) section:
        BTreeMap<section::ReviewSectionKind, section::ReviewSectionState>,
    pub(crate) buffer: Option<forge_buffer::document::BufferDocument>,
    pub(crate) id: DocumentId,
    pub(crate) target: PullRequestTarget,
    pub(crate) mode: ReviewMode,
    pub(crate) viewed_file: forge_diff_view::presentation::file_review::ReviewProgress,
    pub(crate) viewed_comparison: Option<section::ReviewComparisonIdentity>,
    edits: EditStore,
    reviewers_loaded: bool,
    metadata_loaded: bool,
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
    pub(crate) walkthrough: Option<walkthrough::ReviewWalkthrough>,
}

/// Validated submission capture, not yet written or committed.
pub(crate) struct SubmissionCapture {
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
    /// Capture the draft while rendering asynchronously without borrowing the live document.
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
                forge_diff::DiffVisibility::All,
            ),
            views: forge_buffer::view::DocumentViews::default(),
            input: BTreeMap::new(),
            rendered_targets: BTreeMap::new(),
            thread_loading: std::collections::BTreeSet::new(),
            render_width: None,
            rendered_comparison: None,
            file: BTreeMap::new(),
            file_loading: std::collections::BTreeSet::new(),
            commit_view: BTreeMap::new(),
            rendered_links: BTreeMap::new(),
            section_revision: 0,
            section: BTreeMap::new(),
            buffer: None,
            id,
            target,
            mode: ReviewMode::Overview,
            viewed_file: Default::default(),
            viewed_comparison: None,
            edits,
            reviewers_loaded: false,
            metadata_loaded: false,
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
    pub fn region_edit(&mut self, mut edit: RegionEdit) -> Result<EditAcknowledgement> {
        self.restore_line_endings(&mut edit)?;
        if self.comments.contains_region(&edit.region) {
            return self.comments.accept(&mut self.edits, edit);
        }
        if edit.region.0 != "review_summary" {
            self.validate_header_region(&edit)?;
        }
        Ok(self.edits.accept(edit)?)
    }

    /// Guard the remote fields independently of editor mappings and rendered permissions.
    fn validate_header_region(&self, edit: &RegionEdit) -> Result<()> {
        ensure!(
            self.mode == ReviewMode::Overview,
            "edit PR fields in Overview"
        );
        let name = edit.region.0.as_str();
        if METADATA.contains(&name) {
            ensure!(self.metadata_loaded, "refresh PR metadata before editing");
            if matches!(name, "status" | "base") {
                ensure!(
                    !self
                        .edits
                        .snapshot(&RegionId("status".into()))?
                        .baseline
                        .eq_ignore_ascii_case("merged"),
                    "merged pull request status and base are read-only"
                );
            }
        }
        ensure!(
            name == "body" || !edit.text.contains(['\n', '\r']),
            "invalid single-line PR field: {name}"
        );
        Ok(())
    }

    /// Captures PR fields and published comment edits without rendering typing-time document
    /// patches. Draft comments and the review summary are saved only through draft operations.
    pub fn capture_draft(&mut self, mut capture: Vec<RegionEdit>) -> Result<()> {
        for edit in &mut capture {
            self.restore_line_endings(edit)?;
            if self.comments.contains_region(&edit.region) {
                self.comments.validate_capture(&self.edits, &edit.region)?;
            }
            ensure!(
                edit.region.0 != "review_summary",
                "the review summary is saved through draft operations"
            );
            if !self.comments.contains_region(&edit.region) {
                self.validate_header_region(edit)?;
            }
        }
        self.comments.accept_capture(&mut self.edits, capture)?;
        Ok(())
    }

    fn restore_line_endings(&self, edit: &mut RegionEdit) -> Result<()> {
        if !edit.text.contains('\n') || edit.text.contains("\r\n") {
            return Ok(());
        }
        let previous = self.edits.snapshot(&edit.region)?.text;
        if previous.contains("\r\n") {
            let logical = previous.replace("\r\n", "\n");
            if edit.text == logical {
                edit.text = previous.to_owned();
            } else if previous.matches("\r\n").count()
                == previous.bytes().filter(|&b| b == b'\n').count()
            {
                edit.text = edit.text.replace('\n', "\r\n");
            }
        }
        Ok(())
    }

    /// Captures one dirty field group as a mutation while retaining unsubmitted fields.
    pub(crate) fn begin_save(
        &mut self,
        operation_id: String,
        group: SaveGroup,
    ) -> Result<Option<ReviewMutation>> {
        ensure!(
            self.mode == ReviewMode::Overview,
            "save PR fields in Overview"
        );
        ensure!(!self.saving, "review save is already running");
        ensure!(
            self.pending.is_empty()
                && self.pending_comment.is_none()
                && self.restored_uncertain_comment.is_empty(),
            "review save outcome requires reconciliation"
        );
        let (mutation, regions) = if matches!(group, SaveGroup::Reviewers) {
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
        } else if matches!(group, SaveGroup::Field(_)) || self.metadata_dirty()? {
            let selected = if let SaveGroup::Field(edit) = group {
                // Accept and freeze the submitted text under the same document lock.
                let region = edit.region.clone();
                self.capture_draft(vec![edit])?;
                Some(region)
            } else {
                ensure!(self.metadata_loaded, "refresh PR metadata before saving");
                None
            };
            let mut edit =
                forge_github::header::HeaderEdit::pull_request(self.target.node_id.clone());
            let mut regions = Vec::new();
            for name in ["title", "body"].into_iter().chain(METADATA) {
                if selected.as_ref().is_some_and(|region| region.0 != name) {
                    continue;
                }
                let region = RegionId(name.into());
                let field = self.edits.snapshot(&region)?;
                if field.dirty {
                    if matches!(
                        forge_github::header::equivalent(name, field.text, field.baseline),
                        Ok(true)
                    ) {
                        self.edits
                            .restore_confirmed_baseline(&region, field.text.to_owned())?;
                        continue;
                    }
                    edit.set(name, field.baseline, field.text)?;
                    regions.push(region);
                }
            }
            if edit.is_empty() {
                return Ok(None);
            }
            (ReviewMutation::HeaderEdit { edit }, regions)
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

    /// Settles only captured fields. An unknown outcome keeps the submitted fields pending.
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

    /// Preserve submitted spelling if every intended addition and removal is visible.
    /// Other people's concurrent additions must not become removals in a subsequent save.
    pub(crate) fn reconcile_header_values(
        &self,
        values: forge_github::header::HeaderValues,
    ) -> Result<BTreeMap<String, String>> {
        let mut fields = BTreeMap::new();
        for submission in &self.pending {
            let name = submission.region().0.as_str();
            if matches!(name, "labels" | "assignees" | "status") {
                let baseline = self.edits.snapshot(submission.region())?.baseline;
                let mut edit =
                    forge_github::header::HeaderEdit::pull_request(self.target.node_id.clone());
                edit.set(name, baseline, submission.text())?;
                if edit
                    .pending(&values)
                    .is_ok_and(|pending| pending.is_empty())
                {
                    fields.insert(name.to_owned(), submission.text().to_owned());
                }
            }
        }
        for (name, value) in header_rows(values) {
            fields.entry(name.to_owned()).or_insert(value);
        }
        Ok(fields)
    }

    /// Detect edits that require the metadata-aware mutation.
    fn metadata_dirty(&self) -> Result<bool> {
        for name in METADATA {
            let region = RegionId(name.into());
            if self.edits.contains(&region) && self.edits.snapshot(&region)?.dirty {
                return Ok(true);
            }
        }
        Ok(false)
    }

    /// Disable unverified metadata after a failed observation, retaining all drafts.
    pub(crate) fn invalidate_metadata(&mut self) {
        self.metadata_loaded = false;
    }

    /// Identify header fields that can be edited in the current view.
    pub(crate) fn header_editable(&self, name: &str, merged: bool) -> bool {
        self.mode == ReviewMode::Overview
            && (!METADATA.contains(&name) || self.metadata_loaded)
            && !(merged && matches!(name, "status" | "base"))
    }

    /// Install complete metadata without overwriting drafts or pending submissions.
    pub(crate) fn refresh_metadata(
        &mut self,
        values: forge_github::header::HeaderValues,
    ) -> Result<()> {
        self.metadata_loaded = false;
        for (name, value) in header_rows(values) {
            let region = RegionId(name.into());
            if !self.edits.contains(&region) {
                self.edits.insert(region, RegionRevision(0), value)?;
                continue;
            }
            let field = self.edits.snapshot(&region)?;
            if !field.dirty
                && !field.uncertain
                && field.pending_saves == 0
                && field.remote.is_none()
                && !matches!(
                    forge_github::header::equivalent(name, field.text, &value),
                    Ok(true)
                )
            {
                self.edits.refresh(&region, field.revision, value)?;
            }
        }
        self.metadata_loaded = true;
        Ok(())
    }

    /// Updates clean PR fields from a remote refresh while retaining local edits and pending saves.
    pub(crate) fn refresh_fields(&mut self, text: PullRequestEdit) -> Result<()> {
        text.validate()?;
        for (name, value) in [("title", text.title), ("body", text.body)] {
            if let Some(value) = value {
                let region = RegionId(name.into());
                let field = self.edits.snapshot(&region)?;
                if !field.dirty
                    && !field.uncertain
                    && field.pending_saves == 0
                    && field.remote.is_none()
                {
                    let revision = field.revision;
                    self.edits.refresh(&region, revision, value)?;
                }
            }
        }
        Ok(())
    }

    /// Applies a read-only observation to unresolved captures while preserving all current text.
    /// If byte admission fails, unreconciled captures remain available for another observation.
    pub(crate) fn reconcile(&mut self, remote_fields: BTreeMap<String, String>) -> Result<()> {
        ensure!(!self.saving, "review save is still running");
        while let Some(submission) = self.pending.last() {
            let value = remote_fields
                .get(&submission.region().0)
                .context("PR observation omitted captured field")?;
            self.edits.reconcile_save(submission, value.clone())?;
            self.pending.pop();
        }
        self.pending_operation = None;
        Ok(())
    }

    pub fn snapshot(&self) -> Result<ReviewSnapshot> {
        let mut field = Vec::with_capacity(3);
        let names = ["title", "body"]
            .into_iter()
            .chain(self.reviewers_loaded.then_some("reviewers"))
            .chain(
                METADATA
                    .into_iter()
                    .filter(|name| self.edits.contains(&RegionId((*name).into()))),
            );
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
                    viewed_file: Some(Vec::new()),
                    comparison: None,
                })
            })
            .transpose()
    }

    fn has_batched_draft(&self) -> bool {
        self.edits.contains(&RegionId("review_summary".into()))
    }

    pub(crate) fn current_review_progress(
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
    pub(crate) fn capture_submission(
        &self,
        operation_id: String,
        summary: String,
        verdict: ReviewVerdict,
    ) -> Result<std::result::Result<SubmissionCapture, ReviewSubmissionBlock>> {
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
        Ok(Ok(SubmissionCapture {
            operation_id,
            mutation,
            sequence,
            summary,
        }))
    }

    /// Freeze the reviewed draft while its captured submission is in progress.
    pub(crate) fn begin_submission(&mut self, capture: &SubmissionCapture) -> Result<()> {
        self.edits.restore_confirmed_baseline(
            &RegionId("review_summary".into()),
            capture.summary.clone(),
        )?;
        self.batched_operation = Some(capture.operation_id.clone());
        self.batched_capture = Some(capture.mutation.clone());
        self.submission_running = true;
        Ok(())
    }

    /// Release the capture after a final result and clear the draft if GitHub recorded the review.
    pub(crate) fn settle_batched_submission(&mut self, confirmed: bool) -> Result<()> {
        if confirmed {
            self.edits
                .replace_saved_text(&RegionId("review_summary".into()), String::new())?;
            self.comments.mark_local_inline_deleted()?;
        }
        self.batched_operation = None;
        self.batched_capture = None;
        self.submission_running = false;
        Ok(())
    }

    /// Clear the closed-unknown hold after the Overview section reads the PR head again.
    pub(crate) fn observe_fresh_head(&mut self) {
        self.submission_fresh_required = false;
    }

    pub(crate) fn set_viewed(
        &mut self,
        selection: &ReviewSelection,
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
            ReviewSelection::Path { path } => {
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
            ReviewSelection::Blocks {
                revision,
                selected_blocks,
                visual,
            } => {
                let buffer = self
                    .buffer
                    .as_ref()
                    .context("PR presentation is unavailable")?;
                ensure!(
                    buffer.revision() == *revision && self.rendered_comparison == comparison,
                    "review selection expired"
                );
                progress.apply_blocks(
                    buffer,
                    selected_blocks,
                    *visual,
                    viewed,
                    "section:Files:Viewed:heading",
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
