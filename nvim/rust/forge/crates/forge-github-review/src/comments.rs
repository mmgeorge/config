use std::collections::{BTreeMap, BTreeSet};

use crate::error::{Context, Result, ensure};
use forge_buffer::MAX_COUNTER;
use forge_buffer::editable::EditAcknowledgement;
use forge_buffer::identity::{DocumentId, RegionId, RegionRevision};
use forge_git::identity::RepositoryPath;
use forge_github::pull_request::PullRequestTarget;
use serde::{Deserialize, Serialize};

use crate::review::ReviewMode;
use forge_buffer::edit::{EditStore, FieldSnapshot, MergeOutcome, RegionEdit};

mod save;
use save::PendingCommentSave;
pub use save::{CommentMutation, CommentSave, CommentSaveAction, CommentSaveOutcome};

#[derive(Clone, Copy, Debug, Eq, Ord, PartialEq, PartialOrd, Serialize, Deserialize)]
#[serde(transparent)]
pub struct CommentId(pub u64);

#[derive(Clone, Copy, Debug, Eq, Ord, PartialEq, PartialOrd, Serialize, Deserialize)]
#[serde(transparent)]
pub struct CommentOccurrenceId(pub u64);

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
    pub anchor: Option<CommentAnchor>,
    pub viewer_did_author: bool,
    pub body: String,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum OccurrenceKind {
    Conversation,
    Inline,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum FocusReason {
    Open,
    Cursor,
}

#[derive(Debug)]
pub struct CommentOccurrence {
    pub comment: CommentId,
    pub kind: OccurrenceKind,
}

#[derive(Debug)]
pub enum CommentActionTarget {
    Comment(CommentOccurrenceId),
    Code(CommentAnchor),
}

#[derive(Debug, Eq, PartialEq)]
pub enum CommentBrowserTarget<'store> {
    Comment(&'store str),
    Code(&'store CommentAnchor),
}

#[derive(Clone, Debug, Serialize, Deserialize, PartialEq)]
pub struct CommentRecord {
    pub region: RegionId,
    pub remote: Option<RemoteCommentIdentity>,
    pub anchor: Option<CommentAnchor>,
    pub viewer_did_author: bool,
    pub reply_to: Option<CommentId>,
    pub deleted: bool,
}

/// Owns comment identity and occurrence focus. Bodies live in the document's shared EditStore.
/// One reply draft per parent survives occurrence changes and remote refreshes.
pub struct CommentStore {
    document: DocumentId,
    target: PullRequestTarget,
    mode: ReviewMode,
    next_comment: u64,
    next_occurrence: u64,
    comment: BTreeMap<CommentId, CommentRecord>,
    remote: BTreeMap<String, CommentId>,
    region: BTreeMap<RegionId, CommentId>,
    occurrence: BTreeMap<CommentOccurrenceId, CommentOccurrence>,
    reply: BTreeMap<CommentId, CommentId>,
    focused: Option<CommentOccurrenceId>,
    pending: BTreeMap<CommentId, PendingCommentSave>,
}

impl CommentStore {
    /// Resolves an accepted region to its document-owned numeric comment identity.
    /// Unadmitted or retired regions return an error without allocating a comment.
    pub fn identity_for_region(&self, region: &RegionId) -> Result<CommentId> {
        self.region
            .get(region)
            .copied()
            .context("unknown comment region")
    }

    /// Admits captured bodies of existing published or conversation comments after all validation
    /// and text reservation. Capacity failures preserve existing fields. Draft comments are saved
    /// through draft operations and are never captured here.
    pub fn accept_capture(
        &mut self,
        edits: &mut EditStore,
        capture: Vec<RegionEdit>,
    ) -> Result<()> {
        self.check_owner(edits)?;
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
    /// than a draft inline comment or reply.
    pub(crate) fn is_published_or_conversation(&self, region: &RegionId) -> bool {
        self.region
            .get(region)
            .is_some_and(|identity| !self.is_local_draft(*identity))
    }

    /// Report whether a comment is a saved draft inline comment or reply: no GitHub identity and an anchor.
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
    /// A reply inherits the anchor of its published inline parent and permits one draft per
    /// parent. An inline draft requires a valid anchor. Replacing a draft keeps its anchor and parent.
    pub fn prepare_local_draft(
        &self,
        existing: Option<CommentId>,
        anchor: Option<CommentAnchor>,
        reply_to: Option<CommentId>,
    ) -> Result<CommentRecord> {
        if let Some(existing) = existing {
            let record = self.local_draft(existing)?;
            return Ok(CommentRecord {
                region: record.region.clone(),
                remote: None,
                anchor: record.anchor.clone(),
                viewer_did_author: true,
                reply_to: record.reply_to,
                deleted: false,
            });
        }
        if let Some(parent) = reply_to {
            let record = self.record(parent)?;
            ensure!(
                record.remote.is_some() && record.anchor.is_some() && !record.deleted,
                "inline reply requires a remote review comment"
            );
            ensure!(
                !self.reply.contains_key(&parent),
                "reply draft already exists"
            );
            return Ok(CommentRecord {
                region: RegionId(String::new()),
                remote: None,
                anchor: record.anchor.clone(),
                viewer_did_author: true,
                reply_to: Some(parent),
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
            reply_to: None,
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
        record: CommentRecord,
        text: String,
    ) -> Result<()> {
        let mut record = record;
        self.check_owner(edits)?;
        if let Some(existing) = self.comment.get(&comment) {
            edits.replace_saved_text(&existing.region, text)?;
            return Ok(());
        }
        ensure!(
            comment.0 == self.next_comment + 1,
            "draft identity reservation expired"
        );
        record.region = RegionId(String::new());
        let reply = record.reply_to;
        let inserted = self.insert(edits, text, record)?;
        ensure!(inserted == comment, "draft identity changed");
        if let Some(parent) = reply {
            self.reply.insert(parent, comment);
        }
        Ok(())
    }

    /// Replace every in-memory draft with stored drafts after a conflict or reopen.
    /// Published comments and their identities stay unchanged.
    pub(crate) fn replace_local_drafts(
        &mut self,
        edits: &mut EditStore,
        stored: Vec<(CommentId, CommentRecord, String)>,
    ) -> Result<()> {
        self.check_owner(edits)?;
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
                existing.reply_to = record.reply_to;
                let region = existing.region.clone();
                if let Some(parent) = record.reply_to {
                    self.reply.insert(parent, identity);
                }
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

    /// Draft inline comments whose anchors name a commit other than `head`. Replies follow their parent.
    pub(crate) fn local_drafts_not_at(&self, head: &str) -> Vec<CommentId> {
        self.comment
            .iter()
            .filter(|(identity, record)| {
                self.is_local_draft(**identity)
                    && !record.deleted
                    && record.reply_to.is_none()
                    && record
                        .anchor
                        .as_ref()
                        .is_some_and(|anchor| anchor.revision != head)
            })
            .map(|(identity, _)| *identity)
            .collect()
    }

    pub(crate) fn set_mode(&mut self, mode: ReviewMode) -> Result<()> {
        ensure!(
            self.pending.is_empty(),
            "comment outcome requires reconciliation"
        );
        self.mode = mode;
        Ok(())
    }
    pub(crate) fn records(&self) -> impl Iterator<Item = (CommentId, &CommentRecord)> {
        self.comment
            .iter()
            .map(|(identity, record)| (*identity, record))
    }

    pub fn new(document: DocumentId, target: PullRequestTarget, mode: ReviewMode) -> Result<Self> {
        document.validate()?;
        target.validate()?;
        Ok(Self {
            document,
            target,
            mode,
            next_comment: 0,
            next_occurrence: 0,
            comment: BTreeMap::new(),
            remote: BTreeMap::new(),
            region: BTreeMap::new(),
            occurrence: BTreeMap::new(),
            reply: BTreeMap::new(),
            focused: None,
            pending: BTreeMap::new(),
        })
    }

    /// Adopts a new remote comment or merges its body into the existing stable owner.
    /// Dirty bodies and reply drafts survive refresh. Metadata changes follow successful text admission.
    pub fn merge(
        &mut self,
        edits: &mut EditStore,
        remote: RemoteComment,
    ) -> Result<(CommentId, MergeOutcome)> {
        self.check_owner(edits)?;
        self.validate_remote(&remote)?;
        if let Some(id) = self.remote.get(&remote.identity.node_id).copied() {
            let existing = self.comment.get(&id).expect("indexed remote comment");
            ensure!(
                !existing.deleted && !self.pending.contains_key(&id),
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
            existing.anchor = remote.anchor;
            existing.viewer_did_author = remote.viewer_did_author;
            return Ok((id, outcome));
        }
        let id = self.insert(
            edits,
            remote.body,
            CommentRecord {
                region: RegionId(String::new()),
                remote: Some(remote.identity),
                anchor: remote.anchor,
                viewer_did_author: remote.viewer_did_author,
                reply_to: None,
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

    /// Accepts native text only for a viewer-authored owner, regardless of its current occurrence.
    pub fn accept(&self, edits: &mut EditStore, edit: RegionEdit) -> Result<EditAcknowledgement> {
        self.check_owner(edits)?;
        let id = self
            .region
            .get(&edit.region)
            .context("unknown comment region")?;
        ensure!(
            self.comment
                .get(id)
                .expect("indexed comment")
                .viewer_did_author,
            "comment is read-only for the current viewer"
        );
        ensure!(!self.record(*id)?.deleted, "comment was deleted remotely");
        Ok(edits.accept(edit)?)
    }

    pub fn contains_region(&self, region: &RegionId) -> bool {
        self.region.contains_key(region)
    }

    pub fn validate_capture(&self, edits: &EditStore, region: &RegionId) -> Result<()> {
        self.check_owner(edits)?;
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
        self.check_owner(edits)?;
        Ok(edits.snapshot(&self.record(id)?.region)?)
    }

    pub(crate) fn mark_local_inline_deleted(&mut self) -> Result<()> {
        ensure!(
            self.pending.is_empty(),
            "comment outcome requires reconciliation"
        );
        for record in self.comment.values_mut() {
            if record.remote.is_none() && record.anchor.is_some() {
                record.deleted = true;
                if let Some(parent) = record.reply_to.take() {
                    self.reply.remove(&parent);
                }
            }
        }
        Ok(())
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
        if let Some(parent) = record.reply_to.take() {
            self.reply.remove(&parent);
        }
        Ok(())
    }

    pub fn add_occurrence(
        &mut self,
        comment: CommentId,
        kind: OccurrenceKind,
    ) -> Result<CommentOccurrenceId> {
        self.record(comment)?;
        ensure!(
            self.next_occurrence < MAX_COUNTER,
            "comment occurrence identity exhausted"
        );
        self.next_occurrence += 1;
        let id = CommentOccurrenceId(self.next_occurrence);
        self.occurrence
            .insert(id, CommentOccurrence { comment, kind });
        Ok(id)
    }

    /// Focuses exactly one occurrence. Conversation comments require the explicit open action.
    pub fn focus(&mut self, occurrence: CommentOccurrenceId, reason: FocusReason) -> Result<()> {
        let visible = self
            .occurrence
            .get(&occurrence)
            .context("unknown comment occurrence")?;
        if reason == FocusReason::Cursor {
            ensure!(
                visible.kind == OccurrenceKind::Inline
                    && self.record(visible.comment)?.viewer_did_author,
                "comment occurrence requires explicit open"
            );
        }
        self.focused = Some(occurrence);
        Ok(())
    }

    pub fn focused(&self) -> Option<CommentOccurrenceId> {
        self.focused
    }

    pub fn remove_occurrence(&mut self, occurrence: CommentOccurrenceId) -> Result<()> {
        self.occurrence
            .remove(&occurrence)
            .context("unknown comment occurrence")?;
        if self.focused == Some(occurrence) {
            self.focused = None;
        }
        Ok(())
    }

    /// Resolves an explicit semantic target. Adjacent source code never inherits a comment URL.
    pub fn browser_target<'store>(
        &'store self,
        target: &'store CommentActionTarget,
    ) -> Result<Option<CommentBrowserTarget<'store>>> {
        match target {
            CommentActionTarget::Code(anchor) => {
                anchor.validate()?;
                Ok(Some(CommentBrowserTarget::Code(anchor)))
            }
            CommentActionTarget::Comment(occurrence) => {
                let visible = self
                    .occurrence
                    .get(occurrence)
                    .context("unknown comment occurrence")?;
                Ok(self
                    .record(visible.comment)?
                    .remote
                    .as_ref()
                    .map(|remote| CommentBrowserTarget::Comment(remote.url.as_str())))
            }
        }
    }

    pub(crate) fn recover_identity(
        &mut self,
        edits: &mut EditStore,
        comment: CommentId,
        remote: Option<RemoteComment>,
    ) -> Result<()> {
        self.check_owner(edits)?;
        let existing = self.record(comment)?;
        ensure!(
            !self.pending.contains_key(&comment),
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
                    .is_none_or(|owner| *owner == comment),
                "recovered remote identity belongs to another comment"
            );
            edits.restore_confirmed_baseline(&existing.region, remote.body)?;
            self.remote.insert(remote.identity.node_id.clone(), comment);
            let record = self.comment.get_mut(&comment).expect("validated comment");
            record.remote = Some(remote.identity);
            record.viewer_did_author = true;
            if let Some(parent) = record.reply_to.take() {
                self.reply.remove(&parent);
            }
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
        self.check_owner(edits)?;
        ensure!(
            identity.0 > self.next_comment && identity.0 <= MAX_COUNTER,
            "stored comment identity is duplicated or unordered"
        );
        if let Some(remote) = &record.remote {
            self.validate_remote(&RemoteComment {
                identity: remote.clone(),
                anchor: record.anchor.clone(),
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
        let reply = record.reply_to;
        if let Some(parent) = reply {
            let parent_record = self
                .comment
                .get(&parent)
                .context("stored reply parent is missing or unordered")?;
            ensure!(
                record.remote.is_none()
                    && parent_record.remote.is_some()
                    && parent_record.anchor.is_some()
                    && parent_record.anchor == record.anchor,
                "stored reply does not match its retained remote parent"
            );
            ensure!(
                record.deleted || !self.reply.contains_key(&parent),
                "stored reply draft owner is duplicated"
            );
        }
        let active_reply = reply.filter(|_| !record.deleted);
        self.next_comment = identity.0 - 1;
        let restored = self.insert(edits, baseline, record)?;
        ensure!(restored == identity, "stored comment identity changed");
        if let Some(parent) = active_reply {
            self.reply.insert(parent, restored);
        }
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

    fn check_owner(&self, edits: &EditStore) -> Result<()> {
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
        if let Some(anchor) = &remote.anchor {
            anchor.validate()?;
        }
        Ok(())
    }
}
