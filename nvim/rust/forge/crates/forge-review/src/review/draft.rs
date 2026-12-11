//! Host-owned local review drafts: the summary, inline comments, and replies a reviewer saves before
//! submission. Each change is written to `review.json` under the draft-file lock after the stored
//! revision is checked, and only then reflected in memory.

use anyhow::{Context, Result, ensure};
use forge_buffer::identity::RegionId;
use serde::{Deserialize, Serialize};
use sha2::{Digest, Sha256};

use super::ReviewDocument;
use crate::comments::{CommentAnchor, CommentId, CommentRecord};

/// Stored top-level draft fields, read under the draft-file lock.
pub(crate) type DraftFields = serde_json::Map<String, serde_json::Value>;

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

/// Content revision of the authored projection of stored draft fields.
/// The projection holds the summary text, every non-deleted authored comment's identity, anchor,
/// reply parent, and text, and the retained submission operation identity.
pub(crate) fn draft_revision(stored: &DraftFields) -> Result<ReviewDraftRevision> {
    let summary = stored
        .get("batched")
        .and_then(|batched| batched.get("summary"))
        .and_then(|summary| summary.get("text"))
        .and_then(serde_json::Value::as_str)
        .unwrap_or("");
    let mut comments = Vec::new();
    if let Some(entries) = stored
        .get("native_comments")
        .and_then(serde_json::Value::as_array)
    {
        for entry in entries {
            let record = entry.get("record").context("stored comment has no record")?;
            let deleted = record
                .get("deleted")
                .and_then(serde_json::Value::as_bool)
                .unwrap_or(false);
            if !is_authored_entry(entry) || deleted {
                continue;
            }
            comments.push(serde_json::json!({
                "identity": entry.get("identity"),
                "anchor": record.get("anchor"),
                "reply_to": record.get("reply_to"),
                "text": entry.get("field").and_then(|field| field.get("text")),
            }));
        }
    }
    let projection = serde_json::json!({
        "summary": summary,
        "comments": comments,
        "submission": stored.get("batched_operation").filter(|value| !value.is_null()),
    });
    let bytes = serde_json::to_vec(&projection)?;
    Ok(ReviewDraftRevision(hex::encode(Sha256::digest(bytes))))
}

/// Report whether a stored `native_comments` entry is a draft inline comment or reply.
fn is_authored_entry(entry: &serde_json::Value) -> bool {
    let record = entry.get("record");
    record
        .and_then(|record| record.get("remote"))
        .is_none_or(serde_json::Value::is_null)
        && record
            .and_then(|record| record.get("anchor"))
            .is_some_and(|anchor| !anchor.is_null())
}

/// Stored fields one owner replaces, applied under the draft-file lock without touching other owners.
pub(crate) struct OwnedDraftPatch {
    /// Owner whose stored fields this patch replaces.
    owner: DraftOwner,
    /// Replacement values for that owner's fields.
    fields: DraftFields,
}

impl OwnedDraftPatch {
    /// Mutable owned fields, for adjusting one entry before the write.
    pub(crate) fn fields_mut(&mut self) -> &mut DraftFields {
        &mut self.fields
    }

    /// Replace this owner's stored fields and keep every other owner's fields.
    /// `native_comments` holds both published and authored entries, so it is merged per entry.
    pub(crate) fn apply(self, stored: &mut DraftFields) -> Result<()> {
        let authored = self.owner == DraftOwner::Authored;
        for (key, value) in self.fields {
            if key == "native_comments" {
                let incoming = value
                    .as_array()
                    .context("owned comment entries are not a list")?;
                let replaced: std::collections::BTreeSet<u64> = incoming
                    .iter()
                    .filter_map(|entry| entry.get("identity").and_then(serde_json::Value::as_u64))
                    .collect();
                let mut entries: Vec<serde_json::Value> = stored
                    .get("native_comments")
                    .and_then(serde_json::Value::as_array)
                    .map(|entries| {
                        entries
                            .iter()
                            .filter(|entry| {
                                is_authored_entry(entry) != authored
                                    && !entry
                                        .get("identity")
                                        .and_then(serde_json::Value::as_u64)
                                        .is_some_and(|identity| replaced.contains(&identity))
                            })
                            .cloned()
                            .collect()
                    })
                    .unwrap_or_default();
                entries.extend(incoming.iter().cloned());
                entries.sort_by_key(|entry| {
                    entry
                        .get("identity")
                        .and_then(serde_json::Value::as_u64)
                        .unwrap_or(0)
                });
                stored.insert(key, serde_json::Value::Array(entries));
                continue;
            }
            stored.insert(key, value);
        }
        Ok(())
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
        if stored_submission_operation(stored).is_some() {
            return Ok(DraftWrite::Frozen);
        }
        // Restoration ignores the stored field's document identity, which changes on every host
        // start, so any recorded identity serves; a draft-only file has none yet.
        let document = stored
            .get("pr_fields")
            .and_then(|fields| fields.get("document"))
            .cloned()
            .unwrap_or_else(|| serde_json::Value::String("review".into()));
        match &self.change {
            PreparedDraftChange::Summary { text } => {
                let summary = stored
                    .get_mut("batched")
                    .and_then(|batched| batched.get_mut("summary"))
                    .context("stored review has no summary")?;
                summary["text"] = text.clone().into();
                summary["baseline"] = text.clone().into();
                summary["dirty"] = false.into();
            }
            PreparedDraftChange::Upsert {
                comment,
                record,
                text,
            } => {
                let entries = stored
                    .entry("native_comments")
                    .or_insert_with(|| serde_json::json!([]))
                    .as_array_mut()
                    .context("stored comments are not a list")?;
                if let Some(existing) = entries.iter_mut().find(|candidate| {
                    candidate.get("identity").and_then(serde_json::Value::as_u64) == Some(comment.0)
                }) {
                    ensure!(is_authored_entry(existing), "stored comment is not a draft");
                    existing["field"]["text"] = text.clone().into();
                    existing["field"]["baseline"] = text.clone().into();
                    existing["field"]["dirty"] = false.into();
                } else {
                    // The stored field is the pristine state `commit_local_draft` creates in memory.
                    let region = format!("comment-{}/body", comment.0);
                    let mut stored_record = serde_json::to_value(record)?;
                    stored_record["region"] = region.clone().into();
                    let entry = serde_json::json!({"identity": comment, "record": stored_record,
                        "field": {"document": document, "comment": comment, "region": region,
                            "revision": 0, "sequence": 0, "text": text, "baseline": text,
                            "conflict": null, "dirty": false, "uncertain": false, "saving": false,
                            "deleted": false, "viewer_did_author": true,
                            "anchor": record.anchor, "reply_to": record.reply_to},
                        "target": null});
                    entries.push(entry);
                    entries.sort_by_key(|entry| {
                        entry
                            .get("identity")
                            .and_then(serde_json::Value::as_u64)
                            .unwrap_or(0)
                    });
                }
            }
            PreparedDraftChange::Delete { comment } => {
                let entry = stored
                    .get_mut("native_comments")
                    .and_then(serde_json::Value::as_array_mut)
                    .and_then(|entries| {
                        entries.iter_mut().find(|candidate| {
                            candidate.get("identity").and_then(serde_json::Value::as_u64)
                                == Some(comment.0)
                        })
                    })
                    .context("stored draft comment is missing")?;
                entry["record"]["deleted"] = true.into();
                entry["record"]["reply_to"] = serde_json::Value::Null;
                entry["field"]["deleted"] = true.into();
                entry["field"]["reply_to"] = serde_json::Value::Null;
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
                ensure!(!text.trim().is_empty(), "review draft comment body is empty");
                let record = self.comments.prepare_local_draft(comment, anchor, reply_to)?;
                let identity = self.comments.reserve_local_draft(comment)?;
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
        if let Some(summary) = stored
            .get("batched")
            .and_then(|batched| batched.get("summary"))
            .and_then(|summary| summary.get("baseline"))
            .and_then(serde_json::Value::as_str)
            && self.edits.contains(&RegionId("review_summary".into()))
        {
            self.edits.restore_confirmed_baseline(
                &RegionId("review_summary".into()),
                summary.to_owned(),
            )?;
        }
        let mut drafts = Vec::new();
        for entry in stored
            .get("native_comments")
            .and_then(serde_json::Value::as_array)
            .into_iter()
            .flatten()
        {
            if !is_authored_entry(entry) {
                continue;
            }
            let record: CommentRecord = serde_json::from_value(
                entry.get("record").cloned().context("stored draft has no record")?,
            )?;
            if record.deleted {
                continue;
            }
            let identity: CommentId = serde_json::from_value(
                entry.get("identity").cloned().context("stored draft has no identity")?,
            )?;
            let text = entry
                .pointer("/field/baseline")
                .and_then(serde_json::Value::as_str)
                .context("stored draft has no text")?
                .to_owned();
            drafts.push((identity, record, text));
        }
        self.comments.replace_local_drafts(&mut self.edits, drafts)?;
        self.restore_submission_capture(stored)?;
        self.authored_revision = Some(draft_revision(stored)?);
        Ok(())
    }

    /// Restore `batched_operation` and `batched_capture` from stored fields without marking them running.
    fn restore_submission_capture(&mut self, stored: &DraftFields) -> Result<()> {
        let operation = stored_submission_operation(stored).map(str::to_owned);
        let capture = stored
            .get("batched_capture")
            .filter(|value| !value.is_null())
            .map(|value| serde_json::from_value(value.clone()))
            .transpose()?;
        if !self.submission_running {
            self.batched_operation = operation;
            self.batched_capture = capture;
        }
        Ok(())
    }

    /// Committed draft for the editor. Stale flags compare each inline anchor with the retained PR head.
    pub fn draft_state(
        &self,
        submission: Option<ReviewSubmissionState>,
    ) -> Result<ReviewDraftState> {
        let head = self.comparison().map(|comparison| comparison.head_commit.clone());
        let mut comment = Vec::new();
        for (identity, record) in self.comments.records() {
            if record.deleted || !self.comments.is_local_draft(identity) {
                continue;
            }
            let body = self.comments.body(&self.edits, identity)?;
            comment.push(ReviewDraftComment {
                comment: identity,
                anchor: record.anchor.clone().context("draft comment has no anchor")?,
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

    /// Authored fields with a submission capture recorded, built without changing the document.
    pub(crate) fn capture_authored_patch(
        &self,
        prepared: &super::PreparedSubmission,
    ) -> Result<OwnedDraftPatch> {
        let mut patch = self.owned_patch(DraftOwner::Authored)?;
        let fields = &mut patch.fields;
        if let Some(summary) = fields
            .get_mut("batched")
            .and_then(|batched| batched.get_mut("summary"))
        {
            summary["text"] = prepared.summary.clone().into();
            summary["baseline"] = prepared.summary.clone().into();
            summary["dirty"] = false.into();
        }
        fields.insert(
            "batched_operation".into(),
            prepared.operation_id.clone().into(),
        );
        fields.insert(
            "batched_capture".into(),
            serde_json::to_value(&prepared.mutation)?,
        );
        Ok(patch)
    }

    /// Authored fields after a terminal submission outcome. A confirmed review clears the summary
    /// and every draft comment; any terminal outcome clears the capture.
    pub(crate) fn settled_authored_patch(&self, confirmed: bool) -> Result<OwnedDraftPatch> {
        let mut patch = self.owned_patch(DraftOwner::Authored)?;
        let fields = &mut patch.fields;
        fields.insert("batched_operation".into(), serde_json::Value::Null);
        fields.insert("batched_capture".into(), serde_json::Value::Null);
        if confirmed {
            if let Some(summary) = fields
                .get_mut("batched")
                .and_then(|batched| batched.get_mut("summary"))
            {
                summary["text"] = "".into();
                summary["baseline"] = "".into();
                summary["dirty"] = false.into();
            }
            for entry in fields
                .get_mut("native_comments")
                .and_then(serde_json::Value::as_array_mut)
                .into_iter()
                .flatten()
            {
                entry["record"]["deleted"] = true.into();
                entry["record"]["reply_to"] = serde_json::Value::Null;
                entry["field"]["deleted"] = true.into();
                entry["field"]["reply_to"] = serde_json::Value::Null;
            }
        }
        Ok(patch)
    }

    /// Stored fields one owner writes, built from in-memory state.
    pub(crate) fn owned_patch(&self, owner: DraftOwner) -> Result<OwnedDraftPatch> {
        let payload = self.draft_payload()?;
        let mut source = match payload {
            serde_json::Value::Object(fields) => fields,
            _ => anyhow::bail!("review draft payload is not an object"),
        };
        let keys: &[&str] = match owner {
            DraftOwner::Published => &["pr_fields", "pr_pending", "pr_operation", "native_comments"],
            DraftOwner::Authored => &["batched", "batched_operation", "batched_capture", "native_comments"],
            DraftOwner::Viewed => &[super::REVIEW_PROGRESS_KEY],
        };
        let mut fields = DraftFields::new();
        for key in ["repo", "number"].iter().chain(keys) {
            let mut value = source.remove(*key).unwrap_or(serde_json::Value::Null);
            if *key == "native_comments" {
                let authored = owner == DraftOwner::Authored;
                value = serde_json::Value::Array(
                    value
                        .as_array()
                        .into_iter()
                        .flatten()
                        .filter(|entry| is_authored_entry(entry) == authored)
                        .cloned()
                        .collect(),
                );
            }
            fields.insert((*key).to_owned(), value);
        }
        Ok(OwnedDraftPatch { owner, fields })
    }
}

/// Submission operation that freezes the stored draft, if one is retained.
pub(crate) fn stored_submission_operation(stored: &DraftFields) -> Option<&str> {
    stored
        .get("batched_operation")
        .and_then(serde_json::Value::as_str)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn revision_ignores_unrelated_fields_and_changes_with_summary() {
        let mut stored = DraftFields::new();
        stored.insert(
            "batched".into(),
            serde_json::json!({"summary": {"text": "first"}}),
        );
        let first = draft_revision(&stored).unwrap();
        stored.insert("review_progress_v2".into(), serde_json::json!({"progress": {}}));
        assert_eq!(draft_revision(&stored).unwrap(), first);
        stored.insert(
            "batched".into(),
            serde_json::json!({"summary": {"text": "second"}}),
        );
        assert_ne!(draft_revision(&stored).unwrap(), first);
    }

    #[test]
    fn published_and_deleted_comments_do_not_change_the_revision() {
        let mut stored = DraftFields::new();
        let base = draft_revision(&stored).unwrap();
        stored.insert(
            "native_comments".into(),
            serde_json::json!([
                {"identity": 1, "record": {"remote": {"node_id": "n"}, "deleted": false}, "field": {"text": "published"}},
                {"identity": 2, "record": {"remote": null, "deleted": true}, "field": {"text": "gone"}}
            ]),
        );
        assert_eq!(draft_revision(&stored).unwrap(), base);
    }
}
