use crate::error::{Context, Result, ensure};
use forge_buffer::identity::{DocumentId, EditSequence, RegionId, RegionRevision};
use forge_github::comment::{CommentResult, CommentState, CommentTarget};
use forge_github::review_mutation::ReviewMutation;
use serde::{Deserialize, Serialize};

use super::{OwnedDraftPatch, ReviewDocument};
use crate::comments::{
    CommentId, CommentSaveAction, CommentSaveOutcome, RemoteComment, RemoteCommentIdentity,
};

#[derive(Debug, Deserialize)]
#[serde(tag = "operation", rename_all = "snake_case", deny_unknown_fields)]
pub enum ReviewCommentCommand {
    Recover {
        comment: CommentId,
        resolution: Option<forge_github::review_mutation::RecoveryResolution>,
    },
    Load {
        target: Box<CommentTarget>,
    },
    Save {
        comment: CommentId,
        action: CommentSaveAction,
    },
}

#[derive(Clone, Debug, Serialize, Deserialize, PartialEq)]
pub struct ReviewCommentSnapshot {
    pub document: DocumentId,
    pub comment: CommentId,
    pub region: RegionId,
    pub revision: RegionRevision,
    pub sequence: EditSequence,
    pub text: String,
    pub baseline: String,
    pub conflict: Option<String>,
    pub dirty: bool,
    pub(crate) uncertain: bool,
    pub(crate) saving: bool,
    pub deleted: bool,
    pub(crate) viewer_did_author: bool,
}

pub(crate) enum PreparedComment {
    Recovery {
        comment: CommentId,
        resolution: Option<forge_github::review_mutation::RecoveryResolution>,
    },
    Snapshot(ReviewCommentSnapshot),
    Save(CapturedComment),
    Read(CommentTarget),
}

/// One edit or deletion captured with the saved text it submits.
pub(crate) struct CapturedComment {
    pub(crate) comment: CommentId,
    pub(crate) parent_node_id: String,
    pub(crate) sequence: u64,
    pub(crate) operation_id: String,
    pub(crate) mutation: ReviewMutation,
}

impl ReviewDocument {
    pub(crate) fn recover_comment(
        &mut self,
        comment: CommentId,
        result: &CommentResult,
    ) -> Result<ReviewCommentSnapshot> {
        ensure!(
            matches!(
                result,
                CommentResult::Confirmed { .. } | CommentResult::Rejected { .. }
            ),
            "recovery has no terminal comment outcome"
        );
        if let Some(pending) = self.comments.pending_save() {
            ensure!(
                pending == comment,
                "another comment owns the pending mutation"
            );
            match result {
                CommentResult::Confirmed { state } => self
                    .comments
                    .reconcile_save(&mut self.edits, state.as_ref().map(remote_comment))?,
                CommentResult::Rejected { .. } => self.comments.close_unknown(&mut self.edits)?,
                _ => crate::error::bail!("recovery has no terminal comment outcome"),
            }
        } else if let CommentResult::Confirmed { state } = result {
            self.comments.recover_identity(
                &mut self.edits,
                comment,
                state.as_ref().map(remote_comment),
            )?;
        }
        if let CommentResult::Confirmed { state: Some(state) } = result {
            let target = CommentTarget {
                pull_request: self.target.clone(),
                node_id: state.id.clone(),
                database_id: state.database_id,
            };
            state.validate(&target)?;
            self.comment_target.insert(comment, target);
        }
        self.saving = false;
        self.restored_uncertain_comment.remove(&comment);
        self.comment_snapshot(comment)
    }

    /// Published comment fields after a settled mutation, as an owner patch that keeps authored drafts.
    pub(crate) fn comment_settlement_draft(
        &self,
        comment: CommentId,
        result: &CommentResult,
    ) -> Result<OwnedDraftPatch> {
        let mut draft = self.stored_review()?;
        // An unsettled creation from an earlier build can still look like an authored draft.
        draft
            .native_comments
            .retain(|entry| entry.identity == comment || !entry.authored());
        let entry = draft
            .native_comments
            .iter_mut()
            .find(|entry| entry.identity == comment)
            .context("captured comment is absent from durable draft")?;
        let field = &mut entry.field;
        field.saving = false;
        field.uncertain = false;
        match result {
            CommentResult::Confirmed { state: Some(state) } => {
                let target = CommentTarget {
                    pull_request: self.target.clone(),
                    node_id: state.id.clone(),
                    database_id: state.database_id,
                };
                state.validate(&target)?;
                field.baseline = state.body.clone();
                field.dirty = field.text != state.body;
                field.viewer_did_author = state.viewer_did_author;
                field.conflict = None;
                entry.record.remote = Some(RemoteCommentIdentity {
                    node_id: state.id.clone(),
                    database_id: state.database_id,
                    url: state.url.clone(),
                });
                entry.record.viewer_did_author = state.viewer_did_author;
                entry.target = Some(target);
            }
            CommentResult::Confirmed { state: None } => {
                field.deleted = true;
                entry.record.deleted = true;
            }
            CommentResult::Rejected { .. } => {}
            CommentResult::Reconciled { .. } | CommentResult::OutcomeUnknown { .. } => {
                crate::error::bail!("unknown comment outcome cannot acknowledge a draft")
            }
        }
        draft.into_patch(super::DraftOwner::Published)
    }

    pub(crate) fn restore_comments(&mut self, draft: &super::DraftFields) -> Result<()> {
        for stored in draft.review.native_comments.clone().unwrap_or_default() {
            ensure!(
                stored.identity == stored.field.comment,
                "stored comment field identity differs from its owner"
            );
            if let Some(target) = &stored.target {
                target.validate()?;
                ensure!(
                    target.pull_request.repository == self.target.repository
                        && target.pull_request.number == self.target.number
                        && target.pull_request.node_id == self.target.node_id,
                    "stored comment target belongs to another pull request"
                );
                let remote = stored
                    .record
                    .remote
                    .as_ref()
                    .context("stored comment target has no remote identity")?;
                ensure!(
                    remote.node_id == target.node_id && remote.database_id == target.database_id,
                    "stored comment target differs from its remote identity"
                );
            } else {
                ensure!(
                    stored.record.remote.is_none(),
                    "stored remote comment has no target"
                );
            }
            let identity = stored.identity;
            self.comments.restore(
                &mut self.edits,
                identity,
                stored.record,
                stored.field.baseline.clone(),
            )?;
            let region = self.comments.record(identity)?.region.clone();
            ensure!(
                stored.field.region == region,
                "stored comment region differs from its owner"
            );
            if stored.field.saving || stored.field.uncertain {
                self.restored_uncertain_comment.insert(identity);
            }
            self.edits.restore_field(
                region,
                forge_buffer::edit::FieldRestoration {
                    revision: stored.field.revision,
                    sequence: stored.field.sequence,
                    text: stored.field.text,
                    baseline: stored.field.baseline,
                    remote: stored.field.conflict,
                    pending: None,
                },
            )?;
            if let Some(target) = stored.target {
                self.comment_target.insert(identity, target);
            }
        }
        Ok(())
    }

    pub(crate) fn comment_snapshot(&self, comment: CommentId) -> Result<ReviewCommentSnapshot> {
        let record = self.comments.record(comment)?;
        let body = self.comments.body(&self.edits, comment)?;
        Ok(ReviewCommentSnapshot {
            document: self.id.clone(),
            comment,
            region: record.region.clone(),
            revision: body.revision,
            sequence: body.sequence,
            text: body.text.into(),
            baseline: body.baseline.into(),
            conflict: body.remote.map(str::to_owned),
            dirty: !record.deleted && body.dirty,
            uncertain: body.uncertain || self.restored_uncertain_comment.contains(&comment),
            saving: self.saving && self.comments.pending_save() == Some(comment),
            deleted: record.deleted,
            viewer_did_author: record.viewer_did_author,
        })
    }

    pub(crate) fn prepare_comment(
        &mut self,
        command: ReviewCommentCommand,
    ) -> Result<PreparedComment> {
        ensure!(!self.saving, "review save is already running");
        match command {
            ReviewCommentCommand::Recover {
                comment,
                resolution,
            } => {
                self.comments.record(comment)?;
                ensure!(
                    self.pending.is_empty()
                        && self
                            .comments
                            .pending_save()
                            .is_none_or(|pending| pending == comment),
                    "another captured mutation requires recovery"
                );
                Ok(PreparedComment::Recovery {
                    comment,
                    resolution,
                })
            }
            ReviewCommentCommand::Load { target } => {
                ensure!(
                    self.comments.pending_save().is_none(),
                    "comment outcome requires reconciliation"
                );
                target.validate()?;
                ensure!(
                    target.pull_request.repository == self.target.repository
                        && target.pull_request.number == self.target.number
                        && target.pull_request.node_id == self.target.node_id,
                    "comment belongs to another review document"
                );
                Ok(PreparedComment::Read(*target))
            }
            ReviewCommentCommand::Save { comment, action } => {
                ensure!(
                    !self.restored_uncertain_comment.contains(&comment),
                    "comment outcome requires explicit recovery"
                );
                ensure!(
                    self.pending.is_empty() && self.comments.pending_save().is_none(),
                    "review outcome requires reconciliation"
                );
                let record = self.comments.record(comment)?;
                ensure!(
                    record.remote.is_some(),
                    "new comments are saved as review drafts"
                );
                let target = self
                    .comment_target
                    .get(&comment)
                    .cloned()
                    .context("remote comment has no native target")?;
                let Some(text) = self.comments.save(&mut self.edits, comment, action)? else {
                    return Ok(PreparedComment::Snapshot(self.comment_snapshot(comment)?));
                };
                let mutation = comment_mutation(&target, action, text);
                self.saving = true;
                Ok(PreparedComment::Save(CapturedComment {
                    comment,
                    parent_node_id: self.target.node_id.clone(),
                    sequence: self.comment_snapshot(comment)?.sequence.0,
                    operation_id: uuid::Uuid::new_v4().to_string(),
                    mutation,
                }))
            }
        }
    }

    /// Settle one captured edit or deletion.
    pub(crate) fn settle_comment_save(
        &mut self,
        comment: CommentId,
        result: &CommentResult,
    ) -> Result<ReviewCommentSnapshot> {
        self.complete_comment_save(Some(result))?;
        self.comment_snapshot(comment)
    }

    /// Adopt a comment read from GitHub.
    pub(crate) fn adopt_comment_read(
        &mut self,
        target: CommentTarget,
        result: &CommentResult,
    ) -> Result<ReviewCommentSnapshot> {
        let CommentResult::Reconciled { state } = result else {
            crate::error::bail!("comment read omitted its observation");
        };
        let state = state.as_ref().context("comment load omitted remote body")?;
        state.validate(&target)?;
        let (comment, _) = self
            .comments
            .merge(&mut self.edits, remote_comment(state))?;
        self.comment_target.insert(comment, target);
        self.comment_snapshot(comment)
    }

    fn complete_comment_save(&mut self, result: Option<&CommentResult>) -> Result<()> {
        if !self.saving {
            return Ok(());
        }
        let outcome = match result {
            Some(CommentResult::Confirmed { state: Some(state) }) => {
                CommentSaveOutcome::Confirmed(remote_comment(state))
            }
            Some(CommentResult::Confirmed { state: None }) => CommentSaveOutcome::Deleted,
            Some(CommentResult::Rejected { .. }) => CommentSaveOutcome::Rejected,
            _ => CommentSaveOutcome::Uncertain,
        };
        self.saving = false;
        self.comments.complete_save(&mut self.edits, outcome)
    }

    pub(crate) fn abandon_save(&mut self) {
        if self.comments.pending_save().is_some() {
            let _ = self.complete_comment_save(None);
        } else {
            let _ = self.complete_save(None);
        }
    }
}

fn comment_mutation(
    target: &CommentTarget,
    action: CommentSaveAction,
    body: String,
) -> ReviewMutation {
    let comment_id = target.database_id;
    match action {
        CommentSaveAction::Save => ReviewMutation::ConversationEdit { comment_id, body },
        CommentSaveAction::Delete => ReviewMutation::ConversationDelete { comment_id },
    }
}

fn remote_comment(state: &CommentState) -> RemoteComment {
    RemoteComment {
        identity: RemoteCommentIdentity {
            node_id: state.id.clone(),
            database_id: state.database_id,
            url: state.url.clone(),
        },
        viewer_did_author: state.viewer_did_author,
        body: state.body.clone(),
    }
}
