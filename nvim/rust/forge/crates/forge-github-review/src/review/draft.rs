//! Host-owned local review drafts: the summary, inline comments, and replies a reviewer saves before
//! submission. Each change is written to `review.json` under the draft-file lock after the stored
//! revision is checked, and only then reflected in memory.

use crate::error::{Context, Result, ensure};
use forge_buffer::identity::RegionId;
use serde::{Deserialize, Serialize};
use sha2::{Digest, Sha256};

use super::ReviewDocument;
use crate::comments::{CommentAnchor, CommentId, CommentRecord};

/// The shared storage envelope with this editor's portion of the review document.
pub type DraftFields = forge_github::draft::DraftFields<ReviewFields>;

/// Each outer option identifies a field this patch replaces. Nullable fields
/// use an inner option because a stored null explicitly clears the prior value.
#[derive(Clone, Debug, Default, Deserialize, Serialize, PartialEq)]
pub struct ReviewFields {
    #[serde(
        default,
        skip_serializing_if = "Option::is_none",
        deserialize_with = "present"
    )]
    pub(super) pr_fields: Option<PublishedFields>,
    #[serde(
        default,
        skip_serializing_if = "Option::is_none",
        deserialize_with = "present"
    )]
    pub(super) pr_pending: Option<Vec<super::restore::PendingPrField>>,
    #[serde(
        default,
        skip_serializing_if = "Option::is_none",
        deserialize_with = "present"
    )]
    pub(super) pr_operation: Option<Option<String>>,
    #[serde(
        default,
        skip_serializing_if = "Option::is_none",
        deserialize_with = "present"
    )]
    pub(super) native_comments: Option<Vec<super::StoredComment>>,
    #[serde(
        default,
        skip_serializing_if = "Option::is_none",
        deserialize_with = "present"
    )]
    pub batched: Option<Option<StoredSummary>>,
    #[serde(
        default,
        skip_serializing_if = "Option::is_none",
        deserialize_with = "present"
    )]
    pub batched_operation: Option<Option<String>>,
    #[serde(
        default,
        skip_serializing_if = "Option::is_none",
        deserialize_with = "present"
    )]
    pub batched_capture: Option<Option<super::ReviewMutation>>,
    #[serde(
        default,
        skip_serializing_if = "Option::is_none",
        deserialize_with = "saved_progress"
    )]
    pub review_progress_v2: Option<Option<SavedReviewProgress>>,
    #[serde(
        default,
        skip_serializing_if = "Option::is_none",
        deserialize_with = "walkthrough"
    )]
    pub(crate) walkthrough: Option<crate::service::walkthrough::ReviewWalkthrough>,
}

impl forge_github::draft::ReviewPartition for ReviewFields {
    fn merge(&mut self, incoming: Self) {
        if incoming.pr_fields.is_some() {
            self.pr_fields = incoming.pr_fields
        }
        if incoming.pr_pending.is_some() {
            self.pr_pending = incoming.pr_pending
        }
        if incoming.pr_operation.is_some() {
            self.pr_operation = incoming.pr_operation
        }
        if incoming.native_comments.is_some() {
            self.native_comments = incoming.native_comments
        }
        if incoming.batched.is_some() {
            self.batched = incoming.batched
        }
        if incoming.batched_operation.is_some() {
            self.batched_operation = incoming.batched_operation
        }
        if incoming.batched_capture.is_some() {
            self.batched_capture = incoming.batched_capture
        }
        if incoming.review_progress_v2.is_some() {
            self.review_progress_v2 = incoming.review_progress_v2
        }
        if incoming.walkthrough.is_some() {
            self.walkthrough = incoming.walkthrough
        }
    }
}

/// Older documents may contain only the PR fields. Preserve any snapshot
/// metadata that was present without inventing a document ID during restore.
#[derive(Clone, Debug, Deserialize, Serialize, PartialEq)]
pub(super) struct PublishedFields {
    #[serde(skip_serializing_if = "Option::is_none")]
    diff_view: Option<forge_diff_view::view::DiffViewOptions>,
    #[serde(skip_serializing_if = "Option::is_none")]
    document: Option<super::DocumentId>,
    pub(super) field: Vec<super::ReviewField>,
    #[serde(skip_serializing_if = "Option::is_none")]
    summary: Option<super::ReviewField>,
    #[serde(skip_serializing_if = "Option::is_none")]
    saving: Option<bool>,
    #[serde(skip_serializing_if = "Option::is_none")]
    uncertain: Option<bool>,
}

impl From<super::ReviewSnapshot> for PublishedFields {
    fn from(snapshot: super::ReviewSnapshot) -> Self {
        Self {
            diff_view: Some(snapshot.diff_view),
            document: Some(snapshot.document),
            field: snapshot.field,
            summary: snapshot.summary,
            saving: Some(snapshot.saving),
            uncertain: Some(snapshot.uncertain),
        }
    }
}

#[derive(Clone, Debug, Default, Deserialize, Serialize, PartialEq)]
#[serde(deny_unknown_fields)]
pub struct SavedReviewProgress {
    pub progress: forge_diff_view::presentation::file_review::ReviewProgress,
    pub comparison: Option<crate::service::ReviewComparisonIdentity>,
}

#[derive(Clone, Debug, Deserialize, Serialize, PartialEq)]
#[serde(deny_unknown_fields)]
pub struct StoredSummary {
    pub summary: super::ReviewField,
    pub mode: super::ReviewMode,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub viewed_file: Option<Vec<String>>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub comparison: Option<crate::service::ReviewComparisonIdentity>,
}

/// Content identity of the authored draft and its submission state.
/// It is the lowercase hexadecimal SHA-256 of the authored projection of the stored draft, so it
/// survives host restarts and ignores viewed progress, PR metadata, published comments, and walkthroughs.
#[derive(Clone, Debug, Eq, PartialEq, Serialize, Deserialize)]
#[serde(transparent)]
pub struct ReviewDraftRevision(pub String);

/// One local draft change requested by the editor.
#[derive(Debug, Deserialize)]
#[serde(tag = "operation", rename_all = "snake_case", deny_unknown_fields)]
pub enum ReviewDraftOperation {
    /// Replace the saved review summary with exact editor text.
    Summary {
        /// Summary text, including trailing empty rows and CR characters.
        text: String,
    },
    /// Create or replace one draft inline comment or reply.
    Upsert {
        /// Existing draft to replace. Absent creates a new draft.
        comment: Option<CommentId>,
        /// Source range for a new inline comment. Replies inherit their parent's anchor and send none.
        anchor: Option<CommentAnchor>,
        /// Published GitHub review comment that a reply answers.
        reply_to: Option<CommentId>,
        /// Nonblank comment body.
        text: String,
    },
    /// Remove one draft comment or reply locally.
    Delete {
        /// Draft to remove.
        comment: CommentId,
    },
}

/// Which owner writes a group of stored draft fields.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(crate) enum DraftOwner {
    /// PR title, body, reviewers, their pending captures, and published or conversation comment entries.
    Published,
    /// Review summary, draft inline comments and replies, and the submission capture.
    Authored,
    /// Viewed hunk progress and its comparison.
    Viewed,
}

/// Committed local draft delivered to the editor after open, refresh, rebind, or a write.
#[derive(Debug, Serialize)]
pub struct ReviewDraftState {
    /// Revision the editor sends with its next draft operation or submission.
    pub revision: ReviewDraftRevision,
    /// Saved review summary text.
    pub summary: String,
    /// Saved inline comments and replies in stable identity order.
    pub comment: Vec<ReviewDraftComment>,
    /// Retained submission capture. Present while the draft is frozen.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub submission: Option<ReviewSubmissionState>,
}

/// One saved draft card.
#[derive(Debug, Serialize)]
pub struct ReviewDraftComment {
    /// Stable host identity used to reopen, replace, or delete the draft.
    pub comment: CommentId,
    /// Source range the card follows.
    pub anchor: CommentAnchor,
    /// Published parent comment for a reply.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub reply_to: Option<CommentId>,
    /// Saved body text.
    pub text: String,
    /// The anchor names a commit other than the retained PR head. Submission rejects it until edited or removed.
    #[serde(skip_serializing_if = "std::ops::Not::not")]
    pub stale: bool,
}

/// Submission capture retained in the draft and its outcome as known to this host.
#[derive(Debug, Serialize)]
pub struct ReviewSubmissionState {
    /// Operation identity used by `gB` recovery.
    pub operation_id: String,
    /// Current outcome of the captured submission.
    pub phase: ReviewSubmissionPhase,
}

/// Outcome of a retained submission capture.
#[derive(Clone, Copy, Debug, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum ReviewSubmissionPhase {
    /// This host is dispatching the capture now.
    Running,
    /// GitHub may have recorded the review. Only `gB` can settle it.
    OutcomeUnknown,
    /// GitHub confirmed or rejected the review, but the local draft has not recorded that yet.
    SettlementPending,
}

/// Result of one draft operation.
#[derive(Debug, Serialize)]
pub struct ReviewDraftApplyDelivery {
    /// Whether the write committed.
    pub outcome: ReviewDraftApplyOutcome,
    /// Committed draft after the operation, or the stored draft that caused a conflict.
    pub draft: ReviewDraftState,
    /// Draft the operation created or replaced.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub comment: Option<CommentId>,
}

/// Outcome of one draft operation.
#[derive(Clone, Copy, Debug, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum ReviewDraftApplyOutcome {
    /// The write committed.
    Saved,
    /// The stored revision differed from the editor's revision. The editor keeps its text.
    Conflict,
    /// A submission capture freezes the draft until its outcome settles.
    Frozen,
}

/// Result of checking and writing a prepared change under the draft-file lock.
pub(crate) enum DraftWrite {
    /// The change was written. The revision is the new stored revision.
    Saved(ReviewDraftRevision),
    /// The stored revision differed. Nothing was written.
    Conflict,
    /// A stored submission capture froze the draft. Nothing was written.
    Frozen,
}

// The host stored revisions with serde_json's preserve_order feature. Keep
// this field order stable even in builds with a different set of dependencies.
#[derive(Serialize)]
struct AuthoredProjection<'a> {
    summary: &'a str,
    comments: Vec<AuthoredComment<'a>>,
    submission: Option<&'a str>,
}

#[derive(Serialize)]
struct AuthoredComment<'a> {
    identity: CommentId,
    anchor: Option<&'a CommentAnchor>,
    reply_to: Option<CommentId>,
    text: &'a str,
}

fn present<'de, T: Deserialize<'de>, D: serde::Deserializer<'de>>(
    input: D,
) -> Result<Option<T>, D::Error> {
    T::deserialize(input).map(Some)
}

fn saved_progress<'de, D: serde::Deserializer<'de>>(
    input: D,
) -> Result<Option<Option<SavedReviewProgress>>, D::Error> {
    present(input).map_err(|error| {
        serde::de::Error::custom(format!("decode saved PR review progress: {error}"))
    })
}

// A walkthrough is derived from a commit. Ignore an unreadable one without
// blocking unrelated authored text or preventing a new walkthrough.
fn walkthrough<'de, D: serde::Deserializer<'de>>(
    input: D,
) -> Result<Option<crate::service::walkthrough::ReviewWalkthrough>, D::Error> {
    #[derive(Deserialize)]
    #[serde(untagged)]
    enum Saved {
        Current(crate::service::walkthrough::ReviewWalkthrough),
        Obsolete(serde::de::IgnoredAny),
    }
    Ok(match Saved::deserialize(input)? {
        Saved::Current(value) => Some(value),
        Saved::Obsolete(_) => None,
    })
}

/// Hash only the authored summary, live draft comments and retained submission identity.
pub(crate) fn draft_revision(stored: &DraftFields) -> Result<ReviewDraftRevision> {
    let source = &stored.review;
    let summary = source
        .batched
        .as_ref()
        .and_then(Option::as_ref)
        .map_or("", |batched| batched.summary.text.as_str());
    let comments = source
        .native_comments
        .as_deref()
        .unwrap_or_default()
        .iter()
        .filter(|entry| entry.authored() && !entry.record.deleted)
        .map(|entry| AuthoredComment {
            identity: entry.identity,
            anchor: entry.record.anchor.as_ref(),
            reply_to: entry.record.reply_to,
            text: &entry.field.text,
        })
        .collect();
    let projection = AuthoredProjection {
        summary,
        comments,
        submission: source.batched_operation.as_ref().and_then(Option::as_deref),
    };
    let bytes = serde_json::to_vec(&projection)?;
    Ok(ReviewDraftRevision(hex::encode(Sha256::digest(bytes))))
}

/// Stored fields one owner replaces, applied under the draft-file lock without touching other owners.
pub(crate) struct OwnedDraftPatch {
    owner: DraftOwner,
    fields: DraftFields,
    comments: Option<Vec<super::StoredComment>>,
}

impl OwnedDraftPatch {
    /// Settle the captured PR fields without replacing any comment or draft entry.
    pub(crate) fn settled_fields(
        resource: &forge_github::recovery::RecoveryResource,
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

    /// Published comments and local drafts share one list. Replace only this owner's entries.
    pub(crate) fn apply(self, stored: &mut DraftFields) -> Result<()> {
        if let Some(incoming) = self.comments {
            let authored = self.owner == DraftOwner::Authored;
            let replaced: std::collections::BTreeSet<_> =
                incoming.iter().map(|entry| entry.identity).collect();
            let entries = stored.review.native_comments.get_or_insert_default();
            entries.retain(|entry| {
                entry.authored() != authored && !replaced.contains(&entry.identity)
            });
            entries.extend(incoming);
            entries.sort_by_key(|entry| entry.identity);
        }
        stored.merge(self.fields).map_err(Into::into)
    }
}

/// Validated draft change ready to write, with any new identity reserved but not yet committed.
pub(crate) struct PreparedDraftOperation {
    /// Revision the editor observed before this change.
    expected: ReviewDraftRevision,
    /// Exact change to write and then commit.
    change: PreparedDraftChange,
}

/// Exact change a prepared operation writes and then commits.
pub(crate) enum PreparedDraftChange {
    /// New summary text.
    Summary {
        /// Exact summary text.
        text: String,
    },
    /// New or replaced draft comment.
    Upsert {
        /// Reserved or existing identity.
        comment: CommentId,
        /// Stored record, including the resolved anchor and reply parent.
        record: CommentRecord,
        /// Exact body text.
        text: String,
    },
    /// Removed draft comment.
    Delete {
        /// Removed identity.
        comment: CommentId,
    },
}

impl PreparedDraftOperation {
    /// Check the stored revision and write this change into the authored fields.
    /// A conflict or a stored submission capture leaves the stored fields unchanged.
    pub(crate) fn write(&self, stored: &mut DraftFields) -> Result<DraftWrite> {
        if draft_revision(stored)? != self.expected {
            return Ok(DraftWrite::Conflict);
        }
        if stored_submission_operation(stored)?.is_some() {
            return Ok(DraftWrite::Frozen);
        }
        match &self.change {
            PreparedDraftChange::Summary { text } => {
                let batched = stored
                    .review
                    .batched
                    .as_mut()
                    .and_then(Option::as_mut)
                    .context("stored review has no summary")?;
                let field = &mut batched.summary;
                field.text.clone_from(text);
                field.baseline.clone_from(text);
                field.dirty = false;
            }
            PreparedDraftChange::Upsert {
                comment,
                record,
                text,
            } => {
                let entries = stored.review.native_comments.get_or_insert_default();
                if let Some(existing) = entries.iter_mut().find(|entry| entry.identity == *comment)
                {
                    ensure!(existing.authored(), "stored comment is not a draft");
                    existing.field.text.clone_from(text);
                    existing.field.baseline.clone_from(text);
                    existing.field.dirty = false;
                } else {
                    // Draft-only files have no prior document. Restoration assigns the live identity.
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
                        anchor: record.anchor.clone(),
                        reply_to: record.reply_to,
                    };
                    entries.push(super::StoredComment {
                        identity: *comment,
                        record: record.clone(),
                        field,
                        target: None,
                    });
                    entries.sort_by_key(|entry| entry.identity);
                }
            }
            PreparedDraftChange::Delete { comment } => {
                let entries = stored.review.native_comments.get_or_insert_default();
                let entry = entries
                    .iter_mut()
                    .find(|entry| entry.identity == *comment)
                    .context("stored draft comment is missing")?;
                entry.delete_draft();
            }
        }
        Ok(DraftWrite::Saved(draft_revision(stored)?))
    }
}

impl ReviewDocument {
    /// Validate an editor operation against the in-memory draft and reserve any new identity.
    pub(crate) fn prepare_draft_operation(
        &self,
        expected: ReviewDraftRevision,
        operation: ReviewDraftOperation,
    ) -> Result<PreparedDraftOperation> {
        ensure!(
            self.mode == super::ReviewMode::Batched,
            "review drafts require Review mode"
        );
        let change = match operation {
            ReviewDraftOperation::Summary { text } => PreparedDraftChange::Summary { text },
            ReviewDraftOperation::Delete { comment } => {
                self.comments.local_draft(comment)?;
                PreparedDraftChange::Delete { comment }
            }
            ReviewDraftOperation::Upsert {
                comment,
                anchor,
                reply_to,
                text,
            } => {
                ensure!(
                    !text.trim().is_empty(),
                    "review draft comment body is empty"
                );
                let mut record = self
                    .comments
                    .prepare_local_draft(comment, anchor, reply_to)?;
                let identity = self.comments.reserve_local_draft(comment)?;
                record.region = RegionId(format!("comment-{}/body", identity.0));
                PreparedDraftChange::Upsert {
                    comment: identity,
                    record,
                    text,
                }
            }
        };
        Ok(PreparedDraftOperation { expected, change })
    }

    /// Apply a written change in memory. Called only after `PreparedDraftOperation::write` saved it.
    pub(crate) fn commit_draft_operation(
        &mut self,
        prepared: PreparedDraftOperation,
        revision: ReviewDraftRevision,
    ) -> Result<Option<CommentId>> {
        self.authored_revision = Some(revision);
        match prepared.change {
            PreparedDraftChange::Summary { text } => {
                self.edits
                    .restore_confirmed_baseline(&RegionId("review_summary".into()), text)?;
                Ok(None)
            }
            PreparedDraftChange::Delete { comment } => {
                self.comments.delete_local_draft(comment)?;
                Ok(None)
            }
            PreparedDraftChange::Upsert {
                comment,
                record,
                text,
            } => {
                self.comments
                    .commit_local_draft(&mut self.edits, comment, record, text)?;
                Ok(Some(comment))
            }
        }
    }

    /// Replace the in-memory authored draft with stored fields after a conflict or a reopen.
    pub(crate) fn adopt_authored_fields(&mut self, stored: &DraftFields) -> Result<()> {
        if let Some(batched) = stored.review.batched.as_ref().and_then(Option::as_ref)
            && self.edits.contains(&RegionId("review_summary".into()))
        {
            self.edits.restore_confirmed_baseline(
                &RegionId("review_summary".into()),
                batched.summary.baseline.clone(),
            )?;
        }
        let mut drafts = Vec::new();
        for entry in stored.review.native_comments.as_deref().unwrap_or_default() {
            if entry.authored() && !entry.record.deleted {
                drafts.push((
                    entry.identity,
                    entry.record.clone(),
                    entry.field.baseline.clone(),
                ));
            }
        }
        self.comments
            .replace_local_drafts(&mut self.edits, drafts)?;
        self.restore_submission_capture(stored)?;
        self.authored_revision = Some(draft_revision(stored)?);
        Ok(())
    }

    /// Restore `batched_operation` and `batched_capture` from stored fields without marking them running.
    fn restore_submission_capture(&mut self, stored: &DraftFields) -> Result<()> {
        if !self.submission_running {
            self.batched_operation = stored.review.batched_operation.clone().flatten();
            self.batched_capture = stored.review.batched_capture.clone().flatten();
        }
        Ok(())
    }

    /// Committed draft for the editor. Stale flags compare each inline anchor with the retained PR head.
    pub fn draft_state(
        &self,
        submission: Option<ReviewSubmissionState>,
    ) -> Result<ReviewDraftState> {
        let head = self
            .comparison()
            .map(|comparison| comparison.head_commit.clone());
        let mut comment = Vec::new();
        for (identity, record) in self.comments.records() {
            if record.deleted || !self.comments.is_local_draft(identity) {
                continue;
            }
            let body = self.comments.body(&self.edits, identity)?;
            comment.push(ReviewDraftComment {
                comment: identity,
                anchor: record
                    .anchor
                    .clone()
                    .context("draft comment has no anchor")?,
                reply_to: record.reply_to,
                text: body.baseline.to_owned(),
                stale: record.reply_to.is_none()
                    && head.as_ref().is_some_and(|head| {
                        record
                            .anchor
                            .as_ref()
                            .is_some_and(|anchor| &anchor.revision != head)
                    }),
            });
        }
        let summary = if self.edits.contains(&RegionId("review_summary".into())) {
            self.edits
                .snapshot(&RegionId("review_summary".into()))?
                .baseline
                .to_owned()
        } else {
            String::new()
        };
        Ok(ReviewDraftState {
            revision: self
                .authored_revision
                .clone()
                .unwrap_or_else(|| ReviewDraftRevision(String::new())),
            summary,
            comment,
            submission,
        })
    }

    /// Committed draft using this host's submission state, without storage IO.
    pub(crate) fn draft_state_cached(&self) -> Result<Option<ReviewDraftState>> {
        if self.mode != super::ReviewMode::Batched {
            return Ok(None);
        }
        let submission = self
            .batched_operation
            .clone()
            .map(|operation_id| ReviewSubmissionState {
                operation_id,
                phase: if self.submission_running {
                    ReviewSubmissionPhase::Running
                } else {
                    ReviewSubmissionPhase::OutcomeUnknown
                },
            });
        self.draft_state(submission).map(Some)
    }

    /// Authored fields after a terminal submission outcome. A confirmed review clears the summary
    /// and every draft comment; any terminal outcome clears the capture.
    pub(crate) fn settled_authored_patch(&self, confirmed: bool) -> Result<OwnedDraftPatch> {
        let mut draft = self.stored_review()?;
        draft.native_comments.retain(super::StoredComment::authored);
        draft.batched_operation = None;
        draft.batched_capture = None;
        if confirmed {
            if let Some(batched) = &mut draft.batched {
                batched.summary.text.clear();
                batched.summary.baseline.clear();
                batched.summary.dirty = false;
            }
            for entry in &mut draft.native_comments {
                entry.delete_draft();
            }
        }
        draft.into_patch(DraftOwner::Authored)
    }

    /// Select only comments belonging to this owner before publishing the patch.
    pub(crate) fn owned_patch(&self, owner: DraftOwner) -> Result<OwnedDraftPatch> {
        let mut draft = self.stored_review()?;
        draft
            .native_comments
            .retain(|entry| entry.authored() == (owner == DraftOwner::Authored));
        draft.into_patch(owner)
    }
}

impl super::StoredComment {
    /// Identify a local draft independently of its deleted marker.
    pub(super) fn authored(&self) -> bool {
        self.record.remote.is_none() && self.record.anchor.is_some()
    }

    /// Clear both reply links when a draft is removed or successfully published.
    fn delete_draft(&mut self) {
        self.record.deleted = true;
        self.record.reply_to = None;
        self.field.deleted = true;
        self.field.reply_to = None;
    }
}

impl super::StoredReview<'_> {
    /// Encode only the fields this owner replaces under the draft-file lock.
    pub(super) fn into_patch(self, owner: DraftOwner) -> Result<OwnedDraftPatch> {
        let mut fields = DraftFields::new(self.repo, self.number);
        let comments = match owner {
            DraftOwner::Published => {
                fields.review.pr_fields = Some(self.pr_fields.into());
                fields.review.pr_pending = Some(self.pr_pending);
                fields.review.pr_operation = Some(self.pr_operation);
                Some(self.native_comments)
            }
            DraftOwner::Authored => {
                fields.review.batched = Some(self.batched);
                fields.review.batched_operation = Some(self.batched_operation);
                fields.review.batched_capture =
                    Some(self.batched_capture.map(std::borrow::Cow::into_owned));
                Some(self.native_comments)
            }
            DraftOwner::Viewed => {
                fields.review.review_progress_v2 =
                    Some(self.review_progress_v2.map(|progress| SavedReviewProgress {
                        progress: progress.progress.into_owned(),
                        comparison: progress.comparison,
                    }));
                None
            }
        };
        Ok(OwnedDraftPatch {
            owner,
            fields,
            comments,
        })
    }
}

/// Release a submission whose durable journal no longer exists.
pub(crate) fn clear_submission_capture(stored: &mut DraftFields) -> Result<()> {
    stored.review.batched_operation = Some(None);
    stored.review.batched_capture = Some(None);
    Ok(())
}

/// Submission operation that freezes the stored draft, if one is retained.
pub(crate) fn stored_submission_operation(stored: &DraftFields) -> Result<Option<&str>> {
    Ok(stored
        .review
        .batched_operation
        .as_ref()
        .and_then(Option::as_deref))
}

#[cfg(test)]
mod tests {
    use super::*;

    use crate::review::{ReviewCommentSnapshot, ReviewField, ReviewMode, StoredComment};
    use forge_buffer::identity::{DocumentId, EditSequence, RegionRevision};

    #[test]
    fn revision_tracks_summary_but_ignores_progress_and_inactive_comments() {
        let mut stored = DraftFields::default();
        let summary = |text: &str| {
            Some(Some(StoredSummary {
                mode: ReviewMode::Batched,
                viewed_file: None,
                comparison: None,
                summary: ReviewField {
                    region: RegionId("review_summary".into()),
                    revision: RegionRevision(1),
                    sequence: EditSequence(1),
                    text: text.into(),
                    baseline: String::new(),
                    dirty: true,
                    uncertain: false,
                },
            }))
        };
        stored.review.batched = summary("first");
        let first = draft_revision(&stored).unwrap();
        assert_eq!(
            first.0,
            "12f0d10ab7c20557b05e409f9dd061f37f6f0ba770d649182ff8826fd3fe66c0"
        );
        stored.review.review_progress_v2 = Some(Some(SavedReviewProgress::default()));
        assert_eq!(draft_revision(&stored).unwrap(), first);
        stored.review.batched = summary("second");
        assert_ne!(draft_revision(&stored).unwrap(), first);
        let base = draft_revision(&stored).unwrap();
        stored.review.native_comments =
            Some(vec![inactive_comment(1, false), inactive_comment(2, true)]);
        assert_eq!(draft_revision(&stored).unwrap(), base);
    }

    fn inactive_comment(id: u64, deleted: bool) -> StoredComment {
        let identity = CommentId(id);
        let region = RegionId(format!("comment-{id}"));
        let anchor = Some(CommentAnchor {
            revision: "a".repeat(40),
            path: "source.rs".into(),
            side: crate::comments::CommentSide::Right,
            first_line: 1,
            last_line: 1,
        });
        StoredComment {
            identity,
            target: None,
            record: CommentRecord {
                region: region.clone(),
                anchor: anchor.clone(),
                viewer_did_author: true,
                reply_to: None,
                deleted,
                remote: (!deleted).then(|| crate::comments::RemoteCommentIdentity {
                    node_id: "n".into(),
                    database_id: id,
                    url: "https://github.com/owner/repo".into(),
                }),
            },
            field: ReviewCommentSnapshot {
                document: DocumentId("review".into()),
                comment: identity,
                region,
                revision: RegionRevision(1),
                sequence: EditSequence(1),
                text: "inactive".into(),
                baseline: String::new(),
                conflict: None,
                dirty: false,
                uncertain: false,
                saving: false,
                deleted,
                viewer_did_author: true,
                anchor,
                reply_to: None,
            },
        }
    }
}
