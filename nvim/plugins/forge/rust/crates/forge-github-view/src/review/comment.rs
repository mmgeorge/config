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

pub(crate) fn recover_comment(
    document: &mut ReviewDocument,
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
    if let Some(pending) = document.comments.pending_save() {
        ensure!(
            pending == comment,
            "another comment owns the pending mutation"
        );
        match result {
            CommentResult::Confirmed { state } => document
                .comments
                .reconcile_save(&mut document.edits, state.as_ref().map(remote_comment))?,
            CommentResult::Rejected { .. } => document.comments.close_unknown(&mut document.edits)?,
            _ => crate::error::bail!("recovery has no terminal comment outcome"),
        }
    } else if let CommentResult::Confirmed { state } = result {
        document.comments.recover_identity(
            &mut document.edits,
            comment,
            state.as_ref().map(remote_comment),
        )?;
    }
    if let CommentResult::Confirmed { state: Some(state) } = result {
        let target = CommentTarget {
            pull_request: document.target.clone(),
            node_id: state.id.clone(),
            database_id: state.database_id,
        };
        state.validate(&target)?;
        document.comment_target.insert(comment, target);
    }
    document.saving = false;
    document.restored_uncertain_comment.remove(&comment);
    comment_snapshot(document, comment)
}

/// Published comment fields after a settled mutation, as an owner patch that keeps authored drafts.
pub(crate) fn comment_settlement_draft(
    document: &ReviewDocument,
    comment: CommentId,
    result: &CommentResult,
) -> Result<OwnedDraftPatch> {
    let mut draft = document.stored_review()?;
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
                pull_request: document.target.clone(),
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
    super::draft::into_patch(draft, super::DraftOwner::Published)
}

pub(crate) fn restore_comments(document: &mut ReviewDocument, draft: &super::DraftFields) -> Result<()> {
    for stored in draft.review.native_comments.clone().unwrap_or_default() {
        ensure!(
            stored.identity == stored.field.comment,
            "stored comment field identity differs from its owner"
        );
        if let Some(target) = &stored.target {
            target.validate()?;
            ensure!(
                target.pull_request.repository == document.target.repository
                    && target.pull_request.number == document.target.number
                    && target.pull_request.node_id == document.target.node_id,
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
        document.comments.restore(
            &mut document.edits,
            identity,
            stored.record,
            stored.field.baseline.clone(),
        )?;
        let region = document.comments.record(identity)?.region.clone();
        ensure!(
            stored.field.region == region,
            "stored comment region differs from its owner"
        );
        if stored.field.saving || stored.field.uncertain {
            document.restored_uncertain_comment.insert(identity);
        }
        document.edits.restore_field(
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
            document.comment_target.insert(identity, target);
        }
    }
    Ok(())
}

pub(crate) fn comment_snapshot(document: &ReviewDocument, comment: CommentId) -> Result<ReviewCommentSnapshot> {
    let record = document.comments.record(comment)?;
    let body = document.comments.body(&document.edits, comment)?;
    Ok(ReviewCommentSnapshot {
        document: document.id.clone(),
        comment,
        region: record.region.clone(),
        revision: body.revision,
        sequence: body.sequence,
        text: body.text.into(),
        baseline: body.baseline.into(),
        conflict: body.remote.map(str::to_owned),
        dirty: !record.deleted && body.dirty,
        uncertain: body.uncertain || document.restored_uncertain_comment.contains(&comment),
        saving: document.saving && document.comments.pending_save() == Some(comment),
        deleted: record.deleted,
        viewer_did_author: record.viewer_did_author,
    })
}

pub(crate) fn prepare_comment(
    document: &mut ReviewDocument,
    command: ReviewCommentCommand,
) -> Result<PreparedComment> {
    ensure!(!document.saving, "review save is already running");
    match command {
        ReviewCommentCommand::Recover {
            comment,
            resolution,
        } => {
            document.comments.record(comment)?;
            ensure!(
                document.pending.is_empty()
                    && document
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
                document.comments.pending_save().is_none(),
                "comment outcome requires reconciliation"
            );
            target.validate()?;
            ensure!(
                target.pull_request.repository == document.target.repository
                    && target.pull_request.number == document.target.number
                    && target.pull_request.node_id == document.target.node_id,
                "comment belongs to another review document"
            );
            Ok(PreparedComment::Read(*target))
        }
        ReviewCommentCommand::Save { comment, action } => {
            ensure!(
                !document.restored_uncertain_comment.contains(&comment),
                "comment outcome requires explicit recovery"
            );
            ensure!(
                document.pending.is_empty() && document.comments.pending_save().is_none(),
                "review outcome requires reconciliation"
            );
            let record = document.comments.record(comment)?;
            ensure!(
                record.remote.is_some(),
                "new comments are saved as review drafts"
            );
            let target = document
                .comment_target
                .get(&comment)
                .cloned()
                .context("remote comment has no native target")?;
            let Some(text) = document.comments.save(&mut document.edits, comment, action)? else {
                return Ok(PreparedComment::Snapshot(comment_snapshot(document, comment)?));
            };
            let mutation = comment_mutation(&target, action, text);
            document.saving = true;
            Ok(PreparedComment::Save(CapturedComment {
                comment,
                parent_node_id: document.target.node_id.clone(),
                sequence: comment_snapshot(document, comment)?.sequence.0,
                operation_id: uuid::Uuid::new_v4().to_string(),
                mutation,
            }))
        }
    }
}

/// Settle one captured edit or deletion.
pub(crate) fn settle_comment_save(
    document: &mut ReviewDocument,
    comment: CommentId,
    result: &CommentResult,
) -> Result<ReviewCommentSnapshot> {
    complete_comment_save(document, Some(result))?;
    comment_snapshot(document, comment)
}

/// Adopt a comment read from GitHub.
pub(crate) fn adopt_comment_read(
    document: &mut ReviewDocument,
    target: CommentTarget,
    result: &CommentResult,
) -> Result<ReviewCommentSnapshot> {
    let CommentResult::Reconciled { state } = result else {
        crate::error::bail!("comment read omitted its observation");
    };
    let state = state.as_ref().context("comment load omitted remote body")?;
    state.validate(&target)?;
    let (comment, _) = document
        .comments
        .merge(&mut document.edits, remote_comment(state))?;
    document.comment_target.insert(comment, target);
    comment_snapshot(document, comment)
}

fn complete_comment_save(document: &mut ReviewDocument, result: Option<&CommentResult>) -> Result<()> {
    if !document.saving {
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
    document.saving = false;
    document.comments.complete_save(&mut document.edits, outcome)
}

pub(crate) fn abandon_save(document: &mut ReviewDocument) {
    if document.comments.pending_save().is_some() {
        let _ = complete_comment_save(document, None);
    } else {
        let _ = document.complete_save(None);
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
