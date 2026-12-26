use serde::Deserialize;

use crate::error::{Context, Result, ensure};

use super::{CommentId, CommentStore, RemoteComment, RemoteCommentIdentity};
use forge_buffer::edit::{EditStore, SaveOutcome, SaveSubmission};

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
pub(super) struct PendingCommentSave {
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

impl CommentStore {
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
