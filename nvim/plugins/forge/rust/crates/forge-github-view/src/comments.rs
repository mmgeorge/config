use std::collections::{BTreeMap, BTreeSet};

use crate::error::{Context, Result, ensure};
use forge_buffer::MAX_COUNTER;
use forge_buffer::identity::{DocumentId, RegionId, RegionRevision};
use forge_git::identity::RepositoryPath;
use forge_github::pull_request::PullRequestTarget;
use forge_github::review_mutation::{DiffSide, ReviewSubmissionComment};
use serde::{Deserialize, Serialize};

use forge_buffer::edit::{EditStore, FieldSnapshot, MergeOutcome, RegionEdit, SaveOutcome, SaveSubmission};

#[derive(Clone, Copy, Debug, Eq, PartialEq, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum CommentSaveAction {
    Save,
    Delete,
}

#[derive(Debug)]
pub enum CommentSaveOutcome {
    Confirmed(RemoteComment),
    Deleted,
    Rejected,
    Uncertain,
}

/// One submitted edit or deletion of a published comment, kept until its outcome settles.
struct PendingCommentSave {
    comment: CommentId,
    action: CommentSaveAction,
    remote: RemoteCommentIdentity,
    submission: SaveSubmission,
    phase: SettlementPhase,
}

#[derive(Clone, Copy, Eq, PartialEq)]
enum SettlementPhase {
    InFlight,
    Uncertain,
}

impl PendingCommentSave {
    fn check_phase(&self, phase: SettlementPhase) -> Result<()> {
        ensure!(
            self.phase == phase,
            "comment save requires a different settlement phase"
        );
        Ok(())
    }

    fn check_remote(&self, remote: &RemoteComment) -> Result<()> {
        ensure!(
            remote.viewer_did_author,
            "mutation observation is not viewer authored"
        );
        ensure!(
            self.remote.node_id == remote.identity.node_id
                && self.remote.database_id == remote.identity.database_id,
            "mutation observation has another identity"
        );
        Ok(())
    }
}

#[derive(Clone, Copy, Debug, Eq, Ord, PartialEq, PartialOrd, Serialize, Deserialize)]
#[serde(transparent)]
pub struct CommentId(pub u64);

#[derive(Clone, Copy, Debug, Eq, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum CommentSide {
    Left,
    Right,
}

/// Immutable source coordinates, independent of the rows used to render a comment occurrence.
#[derive(Clone, Debug, Eq, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct CommentAnchor {
    pub revision: String,
    pub path: String,
    pub side: CommentSide,
    pub first_line: u64,
    pub last_line: u64,
}

impl CommentAnchor {
    pub fn validate(&self) -> Result<()> {
        ensure!(
            (self.revision.len() == 40 || self.revision.len() == 64)
                && self.revision.bytes().all(|byte| byte.is_ascii_hexdigit()),
            "comment anchor requires a full commit identity"
        );
        RepositoryPath::new(self.path.as_bytes().to_vec())?;
        ensure!(
            self.first_line > 0
                && self.first_line <= self.last_line
                && self.last_line <= MAX_COUNTER,
            "invalid comment source range"
        );
        Ok(())
    }

    /// Build the inline comment GitHub receives for a draft at this anchor.
    pub(crate) fn submission(&self, body: &str) -> Result<ReviewSubmissionComment> {
        let side = match self.side {
            CommentSide::Left => DiffSide::Left,
            CommentSide::Right => DiffSide::Right,
        };
        let start_line = (self.first_line != self.last_line)
            .then(|| u32::try_from(self.first_line))
            .transpose()?;
        Ok(ReviewSubmissionComment {
            body: body.into(),
            path: self.path.clone(),
            line: u32::try_from(self.last_line)?,
            side,
            start_line,
            start_side: start_line.map(|_| side),
        })
    }
}

#[derive(Clone, Debug, Eq, PartialEq, Serialize, Deserialize)]
pub struct RemoteCommentIdentity {
    pub node_id: String,
    pub database_id: u64,
    pub url: String,
}

#[derive(Debug)]
pub struct RemoteComment {
    pub identity: RemoteCommentIdentity,
    pub viewer_did_author: bool,
    pub body: String,
}

#[derive(Clone, Debug, Serialize, Deserialize, PartialEq)]
pub struct CommentRecord {
    pub region: RegionId,
    pub(crate) remote: Option<RemoteCommentIdentity>,
    pub anchor: Option<CommentAnchor>,
    pub(crate) viewer_did_author: bool,
    pub(crate) deleted: bool,
}

/// Owns comment identity and edit ownership. Bodies live in the document's shared EditStore.
/// At most one published edit or deletion waits for its GitHub outcome.
pub struct CommentStore {
    document: DocumentId,
    target: PullRequestTarget,
    next_comment: u64,
    comment: BTreeMap<CommentId, CommentRecord>,
    remote: BTreeMap<String, CommentId>,
    region: BTreeMap<RegionId, CommentId>,
    pending: Option<PendingCommentSave>,
}

impl CommentStore {
    /// Admits captured bodies of existing published or conversation comments after all validation
    /// and text reservation. Capacity failures preserve existing fields. Draft comments are saved
    /// through draft operations and are never captured here.
    pub(crate) fn accept_capture(
        &mut self,
        edits: &mut EditStore,
        capture: Vec<RegionEdit>,
    ) -> Result<()> {
        self.check_document(edits)?;
        for edit in &capture {
            if self.contains_region(&edit.region) {
                self.validate_capture(edits, &edit.region)?;
                ensure!(
                    self.is_published_or_conversation(&edit.region),
                    "draft comments are saved through draft operations"
                );
            }
        }
        edits.prepare_capture(capture, &[])?.commit();
        Ok(())
    }

    /// Report whether a region belongs to a published comment or a conversation comment rather
    /// than a draft inline comment.
    pub(crate) fn is_published_or_conversation(&self, region: &RegionId) -> bool {
        self.region
            .get(region)
            .is_some_and(|identity| !self.is_local_draft(*identity))
    }

    /// Report whether a comment is a saved draft inline comment: no GitHub identity and an anchor.
    pub(crate) fn is_local_draft(&self, comment: CommentId) -> bool {
        self.comment
            .get(&comment)
            .is_some_and(|record| record.remote.is_none() && record.anchor.is_some())
    }

    /// Saved draft record, rejecting published, conversation, and deleted comments.
    pub(crate) fn local_draft(&self, comment: CommentId) -> Result<&CommentRecord> {
        let record = self.record(comment)?;
        ensure!(
            self.is_local_draft(comment) && !record.deleted,
            "comment is not a saved review draft"
        );
        Ok(record)
    }

    /// Validate a new or replaced draft and resolve its stored record.
    /// A new draft requires a valid anchor. Replacing a draft keeps its anchor.
    pub fn prepare_local_draft(
        &self,
        existing: Option<CommentId>,
        anchor: Option<CommentAnchor>,
    ) -> Result<CommentRecord> {
        if let Some(existing) = existing {
            let record = self.local_draft(existing)?;
            return Ok(CommentRecord {
                region: record.region.clone(),
                remote: None,
                anchor: record.anchor.clone(),
                viewer_did_author: true,
                deleted: false,
            });
        }
        let anchor = anchor.context("inline draft requires an anchor")?;
        anchor.validate()?;
        u32::try_from(anchor.last_line).context("inline line exceeds GitHub limit")?;
        Ok(CommentRecord {
            region: RegionId(String::new()),
            remote: None,
            anchor: Some(anchor),
            viewer_did_author: true,
            deleted: false,
        })
    }

    /// Identity a prepared draft will use: the existing draft, or the next unallocated identity.
    pub fn reserve_local_draft(&self, existing: Option<CommentId>) -> Result<CommentId> {
        if let Some(existing) = existing {
            return Ok(existing);
        }
        ensure!(
            self.next_comment < MAX_COUNTER,
            "comment identity exhausted"
        );
        Ok(CommentId(self.next_comment + 1))
    }

    /// Insert or replace a draft whose write already committed, setting its saved body as the baseline.
    pub fn commit_local_draft(
        &mut self,
        edits: &mut EditStore,
        comment: CommentId,
        mut record: CommentRecord,
        text: String,
    ) -> Result<()> {
        self.check_document(edits)?;
        if let Some(existing) = self.comment.get(&comment) {
            edits.replace_saved_text(&existing.region, text)?;
            return Ok(());
        }
        ensure!(
            comment.0 == self.next_comment + 1,
            "draft identity reservation expired"
        );
        record.region = RegionId(String::new());
        let inserted = self.insert(edits, text, record)?;
        ensure!(inserted == comment, "draft identity changed");
        Ok(())
    }

    /// Replace every in-memory draft with stored drafts after a conflict or reopen.
    /// Published comments and their identities stay unchanged.
    pub(crate) fn replace_local_drafts(
        &mut self,
        edits: &mut EditStore,
        stored: Vec<(CommentId, CommentRecord, String)>,
    ) -> Result<()> {
        self.check_document(edits)?;
        let kept: BTreeSet<_> = stored.iter().map(|(identity, _, _)| *identity).collect();
        let current: Vec<_> = self
            .comment
            .iter()
            .filter(|(identity, record)| {
                self.is_local_draft(**identity) && !record.deleted && !kept.contains(identity)
            })
            .map(|(identity, _)| *identity)
            .collect();
        for identity in current {
            self.delete_local_draft(identity)?;
        }
        for (identity, record, text) in stored {
            if let Some(existing) = self.comment.get_mut(&identity) {
                ensure!(
                    existing.remote.is_none() && existing.anchor == record.anchor,
                    "stored draft differs from its retained identity"
                );
                existing.deleted = false;
                let region = existing.region.clone();
                edits.replace_saved_text(&region, text)?;
                continue;
            }
            ensure!(
                identity.0 > self.next_comment,
                "stored draft identity is older than retained comments"
            );
            self.restore(edits, identity, record, text)?;
        }
        Ok(())
    }

    /// Draft inline comments whose anchors name a commit other than `head`.
    pub(crate) fn local_drafts_not_at(&self, head: &str) -> Vec<CommentId> {
        self.comment
            .iter()
            .filter(|(identity, record)| {
                self.is_local_draft(**identity)
                    && !record.deleted
                    && record
                        .anchor
                        .as_ref()
                        .is_some_and(|anchor| anchor.revision != head)
            })
            .map(|(identity, _)| *identity)
            .collect()
    }

    pub fn records(&self) -> impl Iterator<Item = (CommentId, &CommentRecord)> {
        self.comment
            .iter()
            .map(|(identity, record)| (*identity, record))
    }

    pub fn new(document: DocumentId, target: PullRequestTarget) -> Result<Self> {
        document.validate()?;
        target.validate()?;
        Ok(Self {
            document,
            target,
            next_comment: 0,
            comment: BTreeMap::new(),
            remote: BTreeMap::new(),
            region: BTreeMap::new(),
            pending: None,
        })
    }

    /// Add a remote comment or merge its body into the existing comment.
    /// Dirty bodies survive refresh. Metadata changes follow successful text admission.
    pub fn merge(
        &mut self,
        edits: &mut EditStore,
        remote: RemoteComment,
    ) -> Result<(CommentId, MergeOutcome)> {
        self.check_document(edits)?;
        self.validate_remote(&remote)?;
        if let Some(id) = self.remote.get(&remote.identity.node_id).copied() {
            let existing = self.comment.get(&id).expect("indexed remote comment");
            ensure!(
                !existing.deleted && self.pending_save() != Some(id),
                "comment is deleted or has a pending mutation"
            );
            ensure!(
                existing
                    .remote
                    .as_ref()
                    .expect("remote identity")
                    .database_id
                    == remote.identity.database_id,
                "remote comment identity changed"
            );
            let outcome = edits.merge(&existing.region, remote.body)?;
            let existing = self.comment.get_mut(&id).expect("indexed remote comment");
            existing.remote = Some(remote.identity);
            existing.viewer_did_author = remote.viewer_did_author;
            return Ok((id, outcome));
        }
        let id = self.insert(
            edits,
            remote.body,
            CommentRecord {
                region: RegionId(String::new()),
                remote: Some(remote.identity),
                anchor: None,
                viewer_did_author: remote.viewer_did_author,
                deleted: false,
            },
        )?;
        Ok((
            id,
            MergeOutcome::Updated {
                revision: RegionRevision(0),
            },
        ))
    }

    pub(crate) fn contains_region(&self, region: &RegionId) -> bool {
        self.region.contains_key(region)
    }

    pub(crate) fn validate_capture(&self, edits: &EditStore, region: &RegionId) -> Result<()> {
        self.check_document(edits)?;
        let id = self.region.get(region).context("unknown comment region")?;
        let comment = self.record(*id)?;
        ensure!(
            comment.viewer_did_author && !comment.deleted,
            "comment is read-only or deleted"
        );
        Ok(())
    }

    pub fn record(&self, id: CommentId) -> Result<&CommentRecord> {
        self.comment.get(&id).context("unknown comment")
    }

    pub fn body<'store>(
        &self,
        edits: &'store EditStore,
        id: CommentId,
    ) -> Result<FieldSnapshot<'store>> {
        self.check_document(edits)?;
        Ok(edits.snapshot(&self.record(id)?.region)?)
    }

    pub(crate) fn delete_local_draft(&mut self, comment: CommentId) -> Result<()> {
        let record = self
            .comment
            .get_mut(&comment)
            .context("unknown review draft")?;
        ensure!(
            record.remote.is_none(),
            "comment is not a local review draft"
        );
        record.deleted = true;
        Ok(())
    }

    pub(crate) fn recover_identity(
        &mut self,
        edits: &mut EditStore,
        comment: CommentId,
        remote: Option<RemoteComment>,
    ) -> Result<()> {
        self.check_document(edits)?;
        let existing = self.record(comment)?;
        ensure!(
            self.pending_save() != Some(comment),
            "comment recovery still owns a save capture"
        );
        if let Some(remote) = remote {
            self.validate_remote(&remote)?;
            ensure!(
                remote.viewer_did_author,
                "recovered mutation has another author"
            );
            if let Some(identity) = &existing.remote {
                ensure!(
                    identity.node_id == remote.identity.node_id
                        && identity.database_id == remote.identity.database_id,
                    "recovered mutation has another comment identity"
                );
            }
            ensure!(
                self.remote
                    .get(&remote.identity.node_id)
                    .is_none_or(|id| *id == comment),
                "recovered remote identity belongs to another comment"
            );
            edits.restore_confirmed_baseline(&existing.region, remote.body)?;
            self.remote.insert(remote.identity.node_id.clone(), comment);
            let record = self.comment.get_mut(&comment).expect("validated comment");
            record.remote = Some(remote.identity);
            record.viewer_did_author = true;
        } else {
            ensure!(
                existing.remote.is_some(),
                "an unknown creation cannot recover as absent"
            );
            self.comment
                .get_mut(&comment)
                .expect("validated comment")
                .deleted = true;
        }
        Ok(())
    }

    pub(crate) fn restore(
        &mut self,
        edits: &mut EditStore,
        identity: CommentId,
        record: CommentRecord,
        baseline: String,
    ) -> Result<()> {
        self.check_document(edits)?;
        ensure!(
            identity.0 > self.next_comment && identity.0 <= MAX_COUNTER,
            "stored comment identity is duplicated or unordered"
        );
        if let Some(remote) = &record.remote {
            self.validate_remote(&RemoteComment {
                identity: remote.clone(),
                viewer_did_author: record.viewer_did_author,
                body: baseline.clone(),
            })?;
            ensure!(
                !self.remote.contains_key(&remote.node_id),
                "stored remote comment identity is duplicated"
            );
        } else if let Some(anchor) = &record.anchor {
            anchor.validate()?;
        }
        self.next_comment = identity.0 - 1;
        let restored = self.insert(edits, baseline, record)?;
        ensure!(restored == identity, "stored comment identity changed");
        Ok(())
    }

    fn insert(
        &mut self,
        edits: &mut EditStore,
        body: String,
        mut record: CommentRecord,
    ) -> Result<CommentId> {
        ensure!(
            self.next_comment < MAX_COUNTER,
            "comment identity exhausted"
        );
        let id = CommentId(self.next_comment + 1);
        if record.region.0.is_empty() {
            record.region = RegionId(format!("comment-{}/body", id.0));
        }
        edits.insert(record.region.clone(), RegionRevision(0), body)?;
        self.next_comment = id.0;
        if let Some(remote) = &record.remote {
            self.remote.insert(remote.node_id.clone(), id);
        }
        self.region.insert(record.region.clone(), id);
        self.comment.insert(id, record);
        Ok(id)
    }

    fn check_document(&self, edits: &EditStore) -> Result<()> {
        ensure!(
            edits.document_id() == &self.document,
            "comment store belongs to a different document"
        );
        Ok(())
    }

    fn validate_remote(&self, remote: &RemoteComment) -> Result<()> {
        let identity = &remote.identity;
        ensure!(
            !identity.node_id.is_empty()
                && identity.node_id.bytes().all(|byte| byte.is_ascii_graphic())
                && identity.database_id > 0
                && identity.database_id <= MAX_COUNTER,
            "invalid remote comment identity"
        );
        let prefix = format!(
            "https://{}/{}/pull/{}#",
            self.target.repository.hostname(),
            self.target.repository.repository_name(),
            self.target.number
        );
        ensure!(
            identity
                .url
                .to_ascii_lowercase()
                .starts_with(&prefix.to_ascii_lowercase())
                && !identity.url.chars().any(char::is_control),
            "comment URL belongs to another resource"
        );
        Ok(())
    }

    /// Get the comment whose edit or deletion has no settled outcome.
    pub fn pending_save(&self) -> Option<CommentId> {
        self.pending.as_ref().map(|pending| pending.comment)
    }

    /// Capture an edit or deletion of a published comment and get its submitted text. A clean
    /// body captures nothing. An unsettled save blocks every later one.
    pub fn save(
        &mut self,
        edits: &mut EditStore,
        comment: CommentId,
        action: CommentSaveAction,
    ) -> Result<Option<String>> {
        self.check_document(edits)?;
        ensure!(self.pending.is_none(), "comment mutation is pending");
        let record = self.record(comment)?;
        ensure!(
            record.viewer_did_author && !record.deleted,
            "comment is not writable"
        );
        let remote = record
            .remote
            .clone()
            .context("comment has no published identity")?;
        if action == CommentSaveAction::Save {
            let body = edits.snapshot(&record.region)?;
            if !body.dirty {
                return Ok(None);
            }
            ensure!(!body.text.trim().is_empty(), "comment body is empty");
        }
        let submission = edits.capture(&record.region)?;
        let text = submission.text().to_owned();
        self.pending = Some(PendingCommentSave {
            comment,
            action,
            remote,
            submission,
            phase: SettlementPhase::InFlight,
        });
        Ok(Some(text))
    }

    /// Apply the remote outcome of the submitted save. Invalid confirmations remain uncertain
    /// and cannot repost.
    pub fn complete_save(
        &mut self,
        edits: &mut EditStore,
        outcome: CommentSaveOutcome,
    ) -> Result<()> {
        self.check_document(edits)?;
        let pending = self.pending.as_mut().context("unknown comment save")?;
        pending.check_phase(SettlementPhase::InFlight)?;
        if matches!(outcome, CommentSaveOutcome::Rejected) {
            edits.complete_save(&pending.submission, SaveOutcome::Rejected)?;
            self.pending = None;
            return Ok(());
        }
        edits.complete_save(&pending.submission, SaveOutcome::Uncertain)?;
        pending.phase = SettlementPhase::Uncertain;
        match outcome {
            CommentSaveOutcome::Confirmed(remote) => {
                ensure!(
                    pending.action == CommentSaveAction::Save,
                    "deletion received a body confirmation"
                );
                ensure!(
                    remote.body == pending.submission.text(),
                    "comment confirmation differs from submitted text"
                );
                self.reconcile_save(edits, Some(remote))
            }
            CommentSaveOutcome::Deleted => {
                ensure!(
                    pending.action == CommentSaveAction::Delete,
                    "non-delete operation received deletion confirmation"
                );
                self.reconcile_save(edits, None)
            }
            CommentSaveOutcome::Rejected | CommentSaveOutcome::Uncertain => Ok(()),
        }
    }

    /// Settle an uncertain save from the comment GitHub shows now, without sending it again.
    /// An absent comment was deleted.
    pub fn reconcile_save(
        &mut self,
        edits: &mut EditStore,
        remote_comment: Option<RemoteComment>,
    ) -> Result<()> {
        self.check_document(edits)?;
        let pending = self.pending.as_ref().context("unknown comment save")?;
        pending.check_phase(SettlementPhase::Uncertain)?;
        if let Some(remote) = &remote_comment {
            self.validate_remote(remote)?;
            pending.check_remote(remote)?;
        }
        let record = self
            .comment
            .get_mut(&pending.comment)
            .context("unknown comment")?;
        match remote_comment {
            Some(remote) => {
                edits.reconcile_save(&pending.submission, remote.body)?;
                record.remote = Some(remote.identity);
            }
            None => {
                edits.reconcile_save(&pending.submission, String::new())?;
                record.deleted = true;
            }
        }
        self.pending = None;
        Ok(())
    }

    /// Give up on an uncertain save and keep its text as an unsaved edit.
    pub(crate) fn close_unknown(&mut self, edits: &mut EditStore) -> Result<()> {
        self.check_document(edits)?;
        let pending = self.pending.as_ref().context("unknown comment save")?;
        pending.check_phase(SettlementPhase::Uncertain)?;
        edits.close_unknown(&pending.submission)?;
        self.pending = None;
        Ok(())
    }
}
