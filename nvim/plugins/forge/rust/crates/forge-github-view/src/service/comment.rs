use super::*;
use crate::review::{
    CapturedComment, PreparedComment, ReviewCommentCommand, ReviewCommentSnapshot,
};
use forge_github::comment::{CommentResult, CommentState, CommentTarget};
use forge_github::error::GithubError;
use forge_github::recovery::{RecoveryPhase, RecoveryResource};
use forge_github::review_mutation::{RecoveryResolution, ReviewMutation, ReviewMutationRequest};

#[derive(Debug, Serialize)]
pub struct ReviewCommentResult {
    pub snapshot: ReviewCommentSnapshot,
    pub(crate) remote: Option<CommentResult>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub patch: Option<forge_buffer::patch::BufferPatch>,
}

impl ReviewService {
    /// Load, edit, delete, or recover a published comment. Settlement writes replace
    /// only published draft fields, so saved review drafts survive.
    pub async fn comment(
        &self,
        id: &DocumentId,
        capture: Vec<forge_buffer::edit::RegionEdit>,
        command: ReviewCommentCommand,
    ) -> Result<ReviewCommentResult> {
        ensure!(
            capture.iter().all(|edit| &edit.document == id),
            "capture belongs to another review"
        );
        self.run_owned(id, move |service, owner| async move {
            let result = service.apply_comment(&owner, capture, command).await?;
            service.publish_comment_result(owner, result).await
        })
        .await
    }

    async fn apply_comment(
        &self,
        owner: &RetainedReview,
        capture: Vec<forge_buffer::edit::RegionEdit>,
        command: ReviewCommentCommand,
    ) -> Result<ReviewCommentResult> {
        let (prepared, resource) = {
            let mut document = owner.document.lock().expect("review document poisoned");
            document.capture_draft(capture)?;
            let prepared = document.prepare_comment(command)?;
            let resource = pull_request_resource(&document.target);
            (prepared, resource)
        };
        match prepared {
            PreparedComment::Recovery {
                comment,
                resolution,
            } => {
                self.recover_comment(owner, resource, comment, resolution)
                    .await
            }
            PreparedComment::Snapshot(snapshot) => {
                let _draft_write = owner.draft_write.lock().await;
                self.write_published_draft(owner, resource).await?;
                Ok(ReviewCommentResult {
                    snapshot,
                    remote: None,
                    patch: None,
                })
            }
            PreparedComment::Save(capture) => self.save_comment(owner, resource, capture).await,
            PreparedComment::Read(target) => self.read_comment(owner, resource, target).await,
        }
    }

    /// Settle a comment operation from its recovery record after its first outcome was lost.
    async fn recover_comment(
        &self,
        owner: &RetainedReview,
        resource: RecoveryResource,
        comment: crate::comments::CommentId,
        resolution: Option<RecoveryResolution>,
    ) -> Result<ReviewCommentResult> {
        let retained = self
            .github
            .recovery_inspect(resource.clone())
            .await?
            .context("comment has no retained recovery operation")?;
        let captured = retained.capture.submitted;
        ensure!(
            captured.resource == resource
                && captured.draft_target.as_deref()
                    == Some(format!("native-comment:{}", comment.0).as_str()),
            "retained operation belongs to another comment draft"
        );
        let phase = if let Some(resolution) = resolution {
            self.github
                .recovery_resolve(
                    owner.remote.clone(),
                    resource.clone(),
                    retained.capture.operation_id.clone(),
                    resolution,
                )
                .await?
                .state
        } else {
            retained.state
        };
        captured
            .edit_sequence
            .context("retained comment has no edit sequence")?;
        let remote = match &phase {
            RecoveryPhase::Confirmed { .. } | RecoveryPhase::UserLinked { .. } => {
                decode_confirmation(&phase, &captured.mutation)?
            }
            RecoveryPhase::Rejected { diagnostic }
            | RecoveryPhase::UserClosedUnknown { diagnostic } => CommentResult::Rejected {
                message: diagnostic.clone(),
            },
            _ => crate::error::bail!("comment outcome remains unresolved"),
        };
        let _draft_write = owner.draft_write.lock().await;
        let draft = owner
            .document
            .lock()
            .expect("review document poisoned")
            .comment_settlement_draft(comment, &remote)?;
        self.settle_draft_patch(resource, captured.operation_id, draft)
            .await?;
        let snapshot = owner
            .document
            .lock()
            .expect("review document poisoned")
            .recover_comment(comment, &remote)?;
        Ok(ReviewCommentResult {
            snapshot,
            remote: Some(remote),
            patch: None,
        })
    }

    /// Send one captured edit or deletion and settle the draft from its outcome.
    async fn save_comment(
        &self,
        owner: &RetainedReview,
        resource: RecoveryResource,
        capture: CapturedComment,
    ) -> Result<ReviewCommentResult> {
        let outcome = async {
            let actor = owner
                .remote
                .read_actor(resource.repository.clone())
                .await
                .map_err(|error| GithubError::from(error).not_started())?;
            self.github
                .review_mutation(
                    owner.remote.clone(),
                    ReviewMutationRequest {
                        parent_node_id: Some(capture.parent_node_id.clone()),
                        resource: resource.clone(),
                        operation_id: capture.operation_id.clone(),
                        actor_node_id: actor.node_id,
                        edit_sequence: Some(capture.sequence),
                        draft_target: Some(format!("native-comment:{}", capture.comment.0)),
                        mutation: capture.mutation.clone(),
                    },
                )
                .await
        }
        .await;
        let translated = match &outcome {
            Ok(record) => match &record.state {
                RecoveryPhase::Confirmed { .. } => {
                    decode_confirmation(&record.state, &capture.mutation)
                }
                RecoveryPhase::Rejected { diagnostic } => Ok(CommentResult::Rejected {
                    message: diagnostic.clone(),
                }),
                RecoveryPhase::OutcomeUnknown { diagnostic } => Ok(CommentResult::OutcomeUnknown {
                    message: diagnostic.clone(),
                }),
                _ => Ok(CommentResult::OutcomeUnknown {
                    message: "comment operation has no terminal outcome".into(),
                }),
            },
            Err(failure) if failure.is_not_started() => Ok(CommentResult::Rejected {
                message: failure.to_string(),
            }),
            Err(failure) => Ok(CommentResult::OutcomeUnknown {
                message: failure.to_string(),
            }),
        }?;
        let _draft_write = owner.draft_write.lock().await;
        if let Ok(record) = &outcome
            && matches!(
                record.state,
                RecoveryPhase::Confirmed { .. } | RecoveryPhase::Rejected { .. }
            )
        {
            let draft = owner
                .document
                .lock()
                .expect("review document poisoned")
                .comment_settlement_draft(capture.comment, &translated)?;
            self.settle_draft_patch(resource, capture.operation_id, draft)
                .await?;
        }
        let snapshot = owner
            .document
            .lock()
            .expect("review document poisoned")
            .settle_comment_save(capture.comment, &translated)?;
        outcome?;
        Ok(ReviewCommentResult {
            snapshot,
            remote: Some(translated),
            patch: None,
        })
    }

    /// Adopt a comment as GitHub shows it now.
    async fn read_comment(
        &self,
        owner: &RetainedReview,
        resource: RecoveryResource,
        target: CommentTarget,
    ) -> Result<ReviewCommentResult> {
        let remote_comment = self
            .github
            .reconcile_comment(owner.remote.clone(), target.clone())
            .await?;
        let _draft_write = owner.draft_write.lock().await;
        let (snapshot, draft) = {
            let mut document = owner.document.lock().expect("review document poisoned");
            let snapshot = document.adopt_comment_read(target, &remote_comment)?;
            (
                snapshot,
                document.owned_patch(crate::review::DraftOwner::Published)?,
            )
        };
        self.write_draft_patch(resource, draft).await?;
        Ok(ReviewCommentResult {
            snapshot,
            remote: Some(remote_comment),
            patch: None,
        })
    }

    async fn publish_comment_result(
        &self,
        owner: Arc<RetainedReview>,
        mut result: ReviewCommentResult,
    ) -> Result<ReviewCommentResult> {
        let _draft_write = owner.draft_write.lock().await;
        let materialized = owner
            .document
            .lock()
            .expect("review document poisoned")
            .buffer
            .is_some();
        if !materialized {
            result.snapshot = owner
                .document
                .lock()
                .expect("review document poisoned")
                .comment_snapshot(result.snapshot.comment)?;
            return Ok(result);
        }
        let analysis = self
            .analysis
            .as_ref()
            .context("comment analysis service is unavailable")?;
        let document_owner = owner.clone();
        analysis
            .run(
                forge_syntax::workers::WorkPriority::Foreground,
                move || -> Result<ReviewCommentResult> {
                    let mut document = document_owner
                        .document
                        .lock()
                        .expect("review document poisoned");
                    result.snapshot = document.comment_snapshot(result.snapshot.comment)?;
                    result.patch = document.update_comment_rows(&result.snapshot)?;
                    Ok(result)
                },
            )
            .await?
            .context("comment update ended without a result")?
    }
}

fn decode_confirmation(phase: &RecoveryPhase, mutation: &ReviewMutation) -> Result<CommentResult> {
    match mutation {
        ReviewMutation::ConversationEdit { .. } => {}
        ReviewMutation::ConversationDelete { .. } => {
            return Ok(CommentResult::Confirmed { state: None });
        }
        _ => crate::error::bail!("retained operation is not a native comment mutation"),
    }
    let receipt = phase.confirmed_comment()?;
    let state = CommentState {
        id: receipt.node_id,
        database_id: receipt.id,
        body: receipt.body,
        url: receipt.html_url,
        viewer_did_author: true,
    };
    Ok(CommentResult::Confirmed { state: Some(state) })
}
