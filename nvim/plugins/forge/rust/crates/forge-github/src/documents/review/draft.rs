//! Host-owned local review drafts: the summary and inline comments a reviewer
//! saves before submission. Each change is written to `review.json` under the
//! draft-file lock after the stored revision is checked, and only then
//! reflected in memory.

use {
  super::{DraftFields, ReviewDocument},
  crate::documents::{
    comments::{CommentAnchor, CommentId, CommentRecord},
    error::{Context, Result, ensure},
  },
  forge_buffer::identity::RegionId,
  crate::{draft::review::{PublishedFields, SavedReviewProgress}, review_mutation::ReviewMutation},
  serde::{Deserialize, Serialize},
  sha2::{Digest, Sha256},
};

impl From<super::ReviewSnapshot> for PublishedFields {
  fn from(snapshot: super::ReviewSnapshot) -> Self {
    Self {
      diff_view: Some(snapshot.diff_view),
      document: Some(snapshot.document),
      field: snapshot.field,
      saving: Some(snapshot.saving),
      uncertain: Some(snapshot.uncertain),
    }
  }
}

/// Content identity of the authored draft.
/// It is the lowercase hexadecimal SHA-256 of the authored fields of the stored
/// draft, so it survives host restarts and ignores viewed progress, PR
/// metadata, published comments, and walkthroughs.
#[derive(Clone, Debug, Eq, PartialEq, Serialize, Deserialize)]
#[serde(transparent)]
pub(crate) struct ReviewDraftRevision(pub String);

/// One local draft change requested by the editor.
#[derive(Debug, Deserialize)]
#[serde(tag = "operation", rename_all = "snake_case", deny_unknown_fields)]
pub(crate) enum ReviewDraftOperation {
  /// Replace the saved review summary with exact editor text.
  Summary {
    /// Summary text, including trailing empty rows and CR characters.
    text: String,
  },
  /// Create or replace one draft inline comment.
  Upsert {
    /// Existing draft to replace. Absent creates a new draft.
    comment: Option<CommentId>,
    /// Source range, required for a new draft.
    anchor: Option<CommentAnchor>,
    /// Nonblank comment body.
    text: String,
  },
  /// Remove one draft comment locally.
  Delete {
    /// Draft to remove.
    comment: CommentId,
  },
}

/// Which owner writes a group of stored draft fields.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(crate) enum DraftOwner {
  /// PR fields, their pending captures, and published or conversation comment
  /// entries.
  Published,
  /// Review summary and draft inline comments.
  Authored,
  /// Viewed hunk progress and its comparison.
  Viewed,
}

/// Committed local draft delivered to the editor after open, refresh, rebind,
/// or a write.
#[derive(Debug, Serialize)]
pub(crate) struct ReviewDraftState {
  /// Revision the editor sends with its next draft operation or submission.
  pub(crate) revision: ReviewDraftRevision,
  /// Saved review summary text.
  pub(crate) summary: String,
  /// Saved inline comments in stable identity order.
  pub(crate) comment: Vec<ReviewDraftComment>,
  /// Submission in progress, or one whose result is not saved to the draft yet.
  #[serde(skip_serializing_if = "Option::is_none")]
  pub(crate) submission: Option<ReviewSubmissionState>,
}

/// One saved draft card.
#[derive(Debug, Serialize)]
pub(crate) struct ReviewDraftComment {
  /// Stable host identity used to reopen, replace, or delete the draft.
  pub(crate) comment: CommentId,
  /// Source range the card follows.
  pub(crate) anchor: CommentAnchor,
  /// Saved body text.
  pub(crate) text: String,
  /// The anchor names a commit other than the retained PR head. Submission
  /// rejects it until edited or removed.
  #[serde(skip_serializing_if = "std::ops::Not::not")]
  pub(crate) stale: bool,
}

/// Submission that locks the draft until it settles.
#[derive(Debug, Serialize)]
pub(crate) struct ReviewSubmissionState {
  /// Operation identity used by `gB` recovery.
  pub(crate) operation_id: String,
  /// Current outcome of the captured submission.
  pub(crate) phase: ReviewSubmissionPhase,
}

/// Progress of a submission that locks the draft.
#[derive(Clone, Copy, Debug, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub(crate) enum ReviewSubmissionPhase {
  /// This host is sending the review now.
  Running,
  /// The draft does not record the result of the submission. Only `gB` can
  /// settle it.
  OutcomeUnknown,
}

/// Result of one draft operation.
#[derive(Debug, Serialize)]
pub(crate) struct ReviewDraftUpdate {
  /// Whether the write committed.
  pub(crate) outcome: ReviewDraftApplyOutcome,
  /// Committed draft after the operation, or the stored draft that caused a
  /// conflict.
  pub(crate) draft: ReviewDraftState,
  /// Draft the operation created or replaced.
  #[serde(skip_serializing_if = "Option::is_none")]
  pub(crate) comment: Option<CommentId>,
}

/// Outcome of one draft operation.
#[derive(Clone, Copy, Debug, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub(crate) enum ReviewDraftApplyOutcome {
  /// The write committed.
  Saved,
  /// The stored revision differed from the editor's revision. The editor keeps
  /// its text.
  Conflict,
}

/// Result of checking and writing a prepared change under the draft-file lock.
pub(crate) enum DraftWrite {
  /// The saved operation and its new draft revision.
  Saved(DraftEdit, ReviewDraftRevision),
  /// The current draft after refusing a write against a stale revision.
  Conflict(Box<DraftFields>),
}

// The host stored revisions with serde_json's preserve_order feature. Keep
// this field order stable even in builds with a different set of dependencies.
#[derive(Serialize)]
struct AuthoredDraft<'a> {
  summary: &'a str,
  comments: Vec<AuthoredComment<'a>>,
}

#[derive(Serialize)]
struct AuthoredComment<'a> {
  identity: CommentId,
  anchor: Option<&'a CommentAnchor>,
  text: &'a str,
}

/// Hash only the authored summary and live draft comments.
pub(crate) fn draft_revision(stored: &DraftFields) -> Result<ReviewDraftRevision> {
  let source = &stored.review;
  let summary = source
    .review_summary
    .as_ref()
    .and_then(Option::as_ref)
    .map_or("", |stored| stored.summary.text.as_str());
  let comments = source
    .native_comments
    .as_deref()
    .unwrap_or_default()
    .iter()
    .filter(|entry| entry.authored() && !entry.record.deleted)
    .map(|entry| AuthoredComment {
      identity: entry.identity,
      anchor: entry.record.anchor.as_ref(),
      text: &entry.field.text,
    })
    .collect();
  let bytes = serde_json::to_vec(&AuthoredDraft { summary, comments })?;
  Ok(ReviewDraftRevision(hex::encode(Sha256::digest(bytes))))
}

/// Remove what a posted review contained. Text saved after the submission was
/// captured stays.
pub(crate) fn clear_submitted(stored: &mut DraftFields, submitted: &ReviewMutation) -> Result<()> {
  let ReviewMutation::ReviewSubmit {
    body,
    commit_id,
    comment,
    ..
  } = submitted
  else {
    crate::documents::error::bail!("recovery record is not a review submission");
  };
  if let Some(Some(saved)) = &mut stored.review.review_summary
    && saved.summary.baseline == *body
  {
    saved.summary.text.clear();
    saved.summary.baseline.clear();
  }
  for entry in stored.review.native_comments.iter_mut().flatten() {
    if let Some(anchor) = &entry.record.anchor
      && entry.authored()
      && Some(&anchor.revision) == commit_id.as_ref()
      && comment.contains(&anchor.submission(&entry.field.baseline)?)
    {
      entry.delete_draft();
    }
  }
  Ok(())
}

/// Stored fields one owner replaces, applied under the draft-file lock without
/// touching other owners.
pub(crate) struct OwnedDraftPatch {
  owner: DraftOwner,
  fields: DraftFields,
  comments: Option<Vec<super::StoredComment>>,
}

impl OwnedDraftPatch {
  /// Settle the captured PR fields without replacing any comment or draft
  /// entry.
  pub(crate) fn settled_fields(
    resource: &crate::recovery::RecoveryResource,
    snapshot: super::ReviewSnapshot,
  ) -> Result<Self> {
    let mut fields = DraftFields::new(resource.repository.repository_name(), resource.number);
    fields.review.pr_fields = Some(snapshot.into());
    fields.review.pr_pending = Some(Vec::new());
    fields.review.pr_operation = Some(None);
    Ok(Self {
      owner: DraftOwner::Published,
      fields,
      comments: None,
    })
  }

  /// Published comments and local drafts share one list. Replace only this
  /// owner's entries.
  pub(crate) fn apply(self, stored: &mut DraftFields) -> Result<()> {
    if let Some(incoming) = self.comments {
      let authored = self.owner == DraftOwner::Authored;
      let replaced: std::collections::BTreeSet<_> =
        incoming.iter().map(|entry| entry.identity).collect();
      let entries = stored.review.native_comments.get_or_insert_default();
      entries.retain(|entry| entry.authored() != authored && !replaced.contains(&entry.identity));
      entries.extend(incoming);
      entries.sort_by_key(|entry| entry.identity);
    }
    stored.merge(self.fields).map_err(Into::into)
  }
}

/// Validated draft change ready to write, with any new identity reserved but
/// not yet committed.
pub(crate) struct DraftEdit {
  /// Revision used by the editor for this change.
  expected: ReviewDraftRevision,
  /// Exact change to write and then commit.
  change: DraftChange,
}

impl DraftEdit {
  /// Check the stored revision and write this change into the authored fields.
  /// A conflict leaves the stored fields unchanged.
  pub(crate) fn write(self, stored: &mut DraftFields) -> Result<DraftWrite> {
    if draft_revision(stored)? != self.expected {
      return Ok(DraftWrite::Conflict(Box::new(stored.clone())));
    }
    match &self.change {
      DraftChange::Summary { text } => {
        let stored = stored
          .review
          .review_summary
          .as_mut()
          .and_then(Option::as_mut)
          .context("stored review has no summary")?;
        let field = &mut stored.summary;
        field.text.clone_from(text);
        field.baseline.clone_from(text);
        field.dirty = false;
      },
      DraftChange::Upsert {
        comment,
        record,
        text,
      } => {
        let entries = stored.review.native_comments.get_or_insert_default();
        if let Some(existing) = entries.iter_mut().find(|entry| entry.identity == *comment) {
          ensure!(existing.authored(), "stored comment is not a draft");
          existing.field.text.clone_from(text);
          existing.field.baseline.clone_from(text);
          existing.field.dirty = false;
        }
        else {
          // Draft-only files have no prior document. Restoration assigns the
          // live identity.
          let document = stored
            .review
            .pr_fields
            .as_ref()
            .and_then(|snapshot| snapshot.document.clone())
            .unwrap_or_else(|| super::DocumentId("review".into()));
          let field = super::ReviewCommentSnapshot {
            document,
            comment: *comment,
            region: record.region.clone(),
            revision: super::RegionRevision(0),
            sequence: super::EditSequence(0),
            text: text.clone(),
            baseline: text.clone(),
            conflict: None,
            dirty: false,
            uncertain: false,
            saving: false,
            deleted: false,
            viewer_did_author: true,
          };
          entries.push(super::StoredComment {
            identity: *comment,
            record: record.clone(),
            field,
            target: None,
          });
          entries.sort_by_key(|entry| entry.identity);
        }
      },
      DraftChange::Delete { comment } => {
        let entries = stored.review.native_comments.get_or_insert_default();
        let entry = entries
          .iter_mut()
          .find(|entry| entry.identity == *comment)
          .context("stored draft comment is missing")?;
        entry.delete_draft();
      },
    }
    Ok(DraftWrite::Saved(self, draft_revision(stored)?))
  }
}

enum DraftChange {
  Summary {
    text: String,
  },
  Upsert {
    comment: CommentId,
    record: CommentRecord,
    text: String,
  },
  Delete {
    comment: CommentId,
  },
}

/// Validate an editor operation against the in-memory draft and reserve any new
/// identity.
pub(crate) fn capture_draft_edit(
  document: &ReviewDocument,
  expected: ReviewDraftRevision,
  operation: ReviewDraftOperation,
) -> Result<DraftEdit> {
  ensure!(document.mode == super::ReviewMode::Batched, "review drafts require Review mode");
  ensure!(
    document.submission_operation.is_none(),
    "the review draft is locked until its submission settles"
  );
  let change = match operation {
    ReviewDraftOperation::Summary { text } => DraftChange::Summary { text },
    ReviewDraftOperation::Delete { comment } => {
      document.comments.local_draft(comment)?;
      DraftChange::Delete { comment }
    },
    ReviewDraftOperation::Upsert {
      comment,
      anchor,
      text,
    } => {
      ensure!(!text.trim().is_empty(), "review draft comment body is empty");
      let mut record = document.comments.prepare_local_draft(comment, anchor)?;
      let identity = document.comments.reserve_local_draft(comment)?;
      record.region = RegionId(format!("comment-{}/body", identity.0));
      DraftChange::Upsert {
        comment: identity,
        record,
        text,
      }
    },
  };
  Ok(DraftEdit { expected, change })
}

/// Apply a written change in memory. Called only after `DraftEdit::write` saved
/// it.
pub(crate) fn apply_saved_draft_edit(
  document: &mut ReviewDocument,
  edit: DraftEdit,
  revision: ReviewDraftRevision,
) -> Result<Option<CommentId>> {
  document.authored_revision = Some(revision);
  match edit.change {
    DraftChange::Summary { text } => {
      document
        .edits
        .restore_confirmed_baseline(&RegionId("review_summary".into()), text)?;
      Ok(None)
    },
    DraftChange::Delete { comment } => {
      document.comments.delete_local_draft(comment)?;
      Ok(None)
    },
    DraftChange::Upsert {
      comment,
      record,
      text,
    } => {
      document
        .comments
        .commit_local_draft(&mut document.edits, comment, record, text)?;
      Ok(Some(comment))
    },
  }
}

/// Replace the in-memory authored draft with stored fields after a conflict or
/// a reopen.
pub(crate) fn adopt_authored_fields(
  document: &mut ReviewDocument,
  stored: &DraftFields,
) -> Result<()> {
  if let Some(saved) = stored
    .review
    .review_summary
    .as_ref()
    .and_then(Option::as_ref)
    && document.edits.contains(&RegionId("review_summary".into()))
  {
    document.edits.restore_confirmed_baseline(
      &RegionId("review_summary".into()),
      saved.summary.baseline.clone(),
    )?;
  }
  let mut drafts = Vec::new();
  for entry in stored.review.native_comments.as_deref().unwrap_or_default() {
    if entry.authored() && !entry.record.deleted {
      drafts.push((entry.identity, entry.record.clone(), entry.field.baseline.clone()));
    }
  }
  document
    .comments
    .replace_local_drafts(&mut document.edits, drafts)?;
  document.authored_revision = Some(draft_revision(stored)?);
  Ok(())
}

/// Committed draft for the editor. Stale flags compare each inline anchor with
/// the retained PR head.
pub(crate) fn draft_state(document: &ReviewDocument) -> Result<ReviewDraftState> {
  let head = document
    .comparison()
    .map(|comparison| comparison.head_commit.clone());
  let mut comment = Vec::new();
  for (identity, record) in document.comments.records() {
    if record.deleted || !document.comments.is_local_draft(identity) {
      continue;
    }
    let body = document.comments.body(&document.edits, identity)?;
    comment.push(ReviewDraftComment {
      comment: identity,
      anchor: record
        .anchor
        .clone()
        .context("draft comment has no anchor")?,
      text: body.baseline.to_owned(),
      stale: head.as_ref().is_some_and(|head| {
        record
          .anchor
          .as_ref()
          .is_some_and(|anchor| &anchor.revision != head)
      }),
    });
  }
  let summary = if document.edits.contains(&RegionId("review_summary".into())) {
    document
      .edits
      .snapshot(&RegionId("review_summary".into()))?
      .baseline
      .to_owned()
  }
  else {
    String::new()
  };
  Ok(ReviewDraftState {
    revision: document
      .authored_revision
      .clone()
      .unwrap_or_else(|| ReviewDraftRevision(String::new())),
    summary,
    comment,
    submission: submission_state(document),
  })
}

fn submission_state(document: &ReviewDocument) -> Option<ReviewSubmissionState> {
  let operation_id = document.submission_operation.clone()?;
  let phase = if document.submission_running {
    ReviewSubmissionPhase::Running
  }
  else {
    ReviewSubmissionPhase::OutcomeUnknown
  };
  Some(ReviewSubmissionState {
    operation_id,
    phase,
  })
}

/// Select only comments belonging to this owner before publishing the patch.
pub(crate) fn owned_patch(document: &ReviewDocument, owner: DraftOwner) -> Result<OwnedDraftPatch> {
  let mut draft = document.stored_review()?;
  draft
    .native_comments
    .retain(|entry| entry.authored() == (owner == DraftOwner::Authored));
  into_patch(draft, owner)
}

/// Encode only the fields this owner replaces under the draft-file lock.
pub(super) fn into_patch(
  draft: super::StoredReview<'_>,
  owner: DraftOwner,
) -> Result<OwnedDraftPatch> {
  let mut fields = DraftFields::new(draft.repo, draft.number);
  let comments = match owner {
    DraftOwner::Published => {
      fields.review.pr_fields = Some(draft.pr_fields.into());
      fields.review.pr_pending = Some(draft.pr_pending);
      fields.review.pr_operation = Some(draft.pr_operation);
      Some(draft.native_comments)
    },
    DraftOwner::Authored => {
      fields.review.review_summary = Some(draft.review_summary);
      Some(draft.native_comments)
    },
    DraftOwner::Viewed => {
      fields.review.review_progress_v2 =
        Some(
          draft
            .review_progress_v2
            .map(|progress| SavedReviewProgress {
              progress: progress.progress.into_owned(),
              comparison: progress.comparison,
            }),
        );
      None
    },
  };
  Ok(OwnedDraftPatch {
    owner,
    fields,
    comments,
  })
}
