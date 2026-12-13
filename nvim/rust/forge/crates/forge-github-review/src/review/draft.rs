//! Host-owned local review drafts: the summary, inline comments, and replies a reviewer saves before
//! submission. Each change is written to `review.json` under the draft-file lock after the stored
//! revision is checked, and only then reflected in memory.

use anyhow::{Context, Result, ensure};
use forge_buffer::identity::RegionId;
use serde::{Deserialize, Serialize};
use sha2::{Digest, Sha256};

use super::ReviewDocument;
use crate::comments::{CommentAnchor, CommentId, CommentRecord};

pub(crate) use forge_github::draft::DraftFields;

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

#[derive(Serialize)]
struct AuthoredProjection<'a> {
    summary: &'a str,
    comments: Vec<AuthoredComment<'a>>,
    submission: Option<&'a str>,
}

#[derive(Serialize)]
struct AuthoredComment<'a> {
    identity: Option<CommentId>,
    anchor: Option<CommentAnchor>,
    reply_to: Option<CommentId>,
    text: Option<&'a str>,
}

#[derive(Deserialize)]
struct SummaryText<'a> {
    #[serde(borrow)]
    summary: DraftText<'a>,
}

#[derive(Deserialize)]
struct DraftText<'a> {
    text: &'a str,
}

#[derive(Deserialize)]
struct RevisionEntry<'a> {
    identity: Option<CommentId>,
    record: RevisionRecord,
    #[serde(borrow)]
    field: Option<DraftText<'a>>,
}

#[derive(Deserialize)]
struct RevisionRecord {
    remote: Option<serde::de::IgnoredAny>,
    anchor: Option<CommentAnchor>,
    reply_to: Option<CommentId>,
    #[serde(default)]
    deleted: bool,
}

#[derive(Deserialize)]
struct RevisionSource<'a> {
    #[serde(borrow)]
    batched: Option<SummaryText<'a>>,
    #[serde(default, borrow)]
    native_comments: Vec<RevisionEntry<'a>>,
    #[serde(borrow)]
    batched_operation: Option<&'a str>,
}

/// Hash only the authored summary, live draft comments and retained submission identity.
/// Other owners can publish progress or remote comments without invalidating an editor.
pub(crate) fn draft_revision(stored: &DraftFields) -> Result<ReviewDraftRevision> {
    let source: RevisionSource = stored.project()?;
    let summary = source.batched.map_or("", |batched| batched.summary.text);
    let comments = source
        .native_comments
        .into_iter()
        .filter_map(|entry| {
            let record = entry.record;
            if record.remote.is_some() || record.anchor.is_none() || record.deleted {
                return None;
            }
            Some(AuthoredComment {
                identity: entry.identity,
                anchor: record.anchor,
                reply_to: record.reply_to,
                text: entry.field.map(|field| field.text),
            })
        })
        .collect();
    // Preserve the historical JSON map key order, including keys inside comment anchors.
    let projection = serde_json::to_value(AuthoredProjection {
        summary,
        comments,
        submission: source.batched_operation,
    })?;
    let bytes = serde_json::to_vec(&projection)?;
    Ok(ReviewDraftRevision(hex::encode(Sha256::digest(bytes))))
}

#[derive(Deserialize, Serialize)]
struct SavedSummary {
    summary: super::ReviewField,
    // Keep the original mode and all legacy markers when editing only the text.
    #[serde(flatten)]
    metadata: serde_json::Map<String, serde_json::Value>,
}

#[derive(Serialize)]
struct PublishedPatch {
    pr_fields: super::ReviewSnapshot,
    pr_pending: Vec<super::restore::PendingPrField>,
    pr_operation: Option<String>,
}

#[derive(Serialize)]
struct AuthoredPatch<'a> {
    batched: Option<super::StoredSummary>,
    batched_operation: Option<String>,
    batched_capture: Option<std::borrow::Cow<'a, super::ReviewMutation>>,
}

#[derive(Serialize)]
struct ViewedPatch<'a> {
    review_progress_v2: Option<super::StoredProgress<'a>>,
}

#[derive(Serialize, Deserialize)]
struct SummaryPatch<T> {
    batched: T,
}

#[derive(Serialize, Deserialize)]
#[serde(bound(deserialize = "T: Deserialize<'de>"))]
pub(super) struct Comments<T = super::StoredComment> {
    #[serde(default)]
    pub(super) native_comments: Vec<T>,
}

#[derive(Deserialize)]
struct DocumentSource {
    #[serde(default)]
    pr_fields: SavedDocument,
}

#[derive(Default, Deserialize)]
struct SavedDocument {
    document: Option<super::DocumentId>,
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
        fields.apply(PublishedPatch {
            pr_fields: snapshot,
            pr_pending: Vec::new(),
            pr_operation: None,
        })?;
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
            let mut entries = stored.project::<Comments>()?.native_comments;
            entries.retain(|entry| {
                entry.authored() != authored && !replaced.contains(&entry.identity)
            });
            entries.extend(incoming);
            entries.sort_by_key(|entry| entry.identity);
            stored.apply(Comments {
                native_comments: entries,
            })?;
        }
        stored.merge(self.fields)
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
                let mut batched = stored
                    .project::<SummaryPatch<SavedSummary>>()
                    .context("stored review has no summary")?
                    .batched;
                let field = &mut batched.summary;
                field.text.clone_from(text);
                field.baseline.clone_from(text);
                field.dirty = false;
                stored.apply(SummaryPatch { batched })?;
            }
            PreparedDraftChange::Upsert {
                comment,
                record,
                text,
            } => {
                let mut entries = stored.project::<Comments>()?.native_comments;
                if let Some(existing) = entries.iter_mut().find(|entry| entry.identity == *comment)
                {
                    ensure!(existing.authored(), "stored comment is not a draft");
                    existing.field.text.clone_from(text);
                    existing.field.baseline.clone_from(text);
                    existing.field.dirty = false;
                } else {
                    // Draft-only files have no prior document. Restoration assigns the live identity.
                    let document = stored
                        .project::<DocumentSource>()?
                        .pr_fields
                        .document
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
                stored.apply(Comments {
                    native_comments: entries,
                })?;
            }
            PreparedDraftChange::Delete { comment } => {
                let mut entries = stored.project::<Comments>()?.native_comments;
                let entry = entries
                    .iter_mut()
                    .find(|entry| entry.identity == *comment)
                    .context("stored draft comment is missing")?;
                entry.delete_draft();
                stored.apply(Comments {
                    native_comments: entries,
                })?;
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
        if let Some(batched) = stored
            .project::<SummaryPatch<Option<SavedSummary>>>()?
            .batched
            && self.edits.contains(&RegionId("review_summary".into()))
        {
            self.edits.restore_confirmed_baseline(
                &RegionId("review_summary".into()),
                batched.summary.baseline,
            )?;
        }
        let mut drafts = Vec::new();
        for entry in stored.project::<Comments>()?.native_comments {
            if entry.authored() && !entry.record.deleted {
                drafts.push((entry.identity, entry.record, entry.field.baseline));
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
        let submission: SubmissionCapture = stored.project()?;
        if !self.submission_running {
            self.batched_operation = submission.batched_operation;
            self.batched_capture = submission.batched_capture;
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
                fields.apply(PublishedPatch {
                    pr_fields: self.pr_fields,
                    pr_pending: self.pr_pending,
                    pr_operation: self.pr_operation,
                })?;
                Some(self.native_comments)
            }
            DraftOwner::Authored => {
                fields.apply(AuthoredPatch {
                    batched: self.batched,
                    batched_operation: self.batched_operation,
                    batched_capture: self.batched_capture,
                })?;
                Some(self.native_comments)
            }
            DraftOwner::Viewed => {
                fields.apply(ViewedPatch {
                    review_progress_v2: self.review_progress_v2,
                })?;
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

#[derive(Default, Deserialize, Serialize)]
struct SubmissionCapture {
    batched_operation: Option<String>,
    batched_capture: Option<super::ReviewMutation>,
}

#[derive(Deserialize)]
struct SubmissionIdentity<'a> {
    #[serde(borrow)]
    batched_operation: Option<&'a str>,
}

/// Release a submission whose durable journal no longer exists.
pub(crate) fn clear_submission_capture(stored: &mut DraftFields) -> Result<()> {
    stored.apply(SubmissionCapture::default())
}

/// Submission operation that freezes the stored draft, if one is retained.
pub(crate) fn stored_submission_operation(stored: &DraftFields) -> Result<Option<&str>> {
    Ok(stored.project::<SubmissionIdentity>()?.batched_operation)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[derive(Serialize)]
    struct Summary {
        summary: Text,
    }
    #[derive(Serialize)]
    struct Text {
        text: &'static str,
    }
    #[derive(Serialize)]
    struct Comment {
        identity: u64,
        record: Record,
        field: Text,
    }
    #[derive(Serialize)]
    struct Record {
        remote: Option<Remote>,
        deleted: bool,
    }
    #[derive(Serialize)]
    struct Remote {
        node_id: &'static str,
    }

    #[test]
    fn revision_tracks_summary_but_ignores_progress_and_inactive_comments() {
        let mut stored = DraftFields::default();
        stored
            .apply(SummaryPatch {
                batched: Summary {
                    summary: Text { text: "first" },
                },
            })
            .unwrap();
        let first = draft_revision(&stored).unwrap();
        stored
            .apply(ViewedPatch {
                review_progress_v2: Some(super::super::StoredProgress {
                    progress: std::borrow::Cow::Owned(Default::default()),
                    comparison: None,
                }),
            })
            .unwrap();
        assert_eq!(draft_revision(&stored).unwrap(), first);
        stored
            .apply(SummaryPatch {
                batched: Summary {
                    summary: Text { text: "second" },
                },
            })
            .unwrap();
        assert_ne!(draft_revision(&stored).unwrap(), first);
        let base = draft_revision(&stored).unwrap();
        stored
            .apply(Comments {
                native_comments: vec![
                    Comment {
                        identity: 1,
                        record: Record {
                            remote: Some(Remote { node_id: "n" }),
                            deleted: false,
                        },
                        field: Text { text: "published" },
                    },
                    Comment {
                        identity: 2,
                        record: Record {
                            remote: None,
                            deleted: true,
                        },
                        field: Text { text: "gone" },
                    },
                ],
            })
            .unwrap();
        assert_eq!(draft_revision(&stored).unwrap(), base);
    }
}
