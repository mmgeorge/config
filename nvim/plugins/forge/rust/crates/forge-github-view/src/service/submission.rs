use forge_buffer::identity::DocumentId;
use forge_github::error::GithubError;
use forge_github::pull_request::PullRequestTarget;
use forge_github::recovery::{RecoveryPhase, RecoveryRecord};
use forge_github::review_mutation::{RecoveryResolution, ReviewMutation, ReviewMutationRequest};

use super::{
    BatchedReviewState, RetainedReview, ReviewService, ReviewSubmissionResult,
    pull_request_resource,
};
use crate::draft::DraftFields;
use crate::error::{Context, Result, ensure};
use crate::review::{
    ReviewDraftApplyOutcome, ReviewDraftOperation, ReviewDraftRevision, ReviewSubmissionBlock,
    ReviewVerdict, clear_submitted,
};

impl ReviewService {
    /// Submit the saved draft with the latest summary and a verdict. The summary is saved and the
    /// draft locked before anything is sent. The lock stays until GitHub's answer is saved.
    pub async fn submit_batched(
        &self,
        id: &DocumentId,
        revision: ReviewDraftRevision,
        summary: String,
        verdict: ReviewVerdict,
    ) -> Result<ReviewSubmissionResult> {
        self.run_owned(id, move |service, owner| async move {
            let draft_write = owner.draft_write.lock().await;
            let (target, captured) = {
                let document = owner.document.lock().expect("review document poisoned");
                (
                    document.target.clone(),
                    document.capture_submission(summary.clone(), verdict)?,
                )
            };
            let mutation = match captured {
                Ok(mutation) => mutation,
                Err(block) => return submission_result(&owner, "blocked", None, Some(block)),
            };
            let saved = service
                .write_draft_operation(
                    &owner,
                    revision,
                    ReviewDraftOperation::Summary { text: summary },
                )
                .await?;
            if saved.outcome == ReviewDraftApplyOutcome::Conflict {
                return submission_result(&owner, "conflict", None, None);
            }
            let operation_id = uuid::Uuid::new_v4().to_string();
            owner
                .document
                .lock()
                .expect("review document poisoned")
                .begin_submission(operation_id.clone());
            drop(draft_write);
            let (outcome, message) = service
                .send_submission(&owner, target, operation_id, mutation)
                .await;
            owner
                .document
                .lock()
                .expect("review document poisoned")
                .submission_running = false;
            submission_result(&owner, outcome, message, None)
        })
        .await
    }

    /// Send one captured review and settle the draft when GitHub gives a definite answer.
    /// An unknown outcome leaves the draft locked and its recovery record on disk.
    async fn send_submission(
        &self,
        owner: &RetainedReview,
        target: PullRequestTarget,
        operation_id: String,
        mutation: ReviewMutation,
    ) -> (&'static str, Option<String>) {
        let sent = async {
            let actor = owner
                .remote
                .read_actor(target.repository.clone())
                .await
                .map_err(|error| GithubError::from(error).not_started())?;
            self.github
                .review_mutation(
                    owner.remote.clone(),
                    ReviewMutationRequest {
                        parent_node_id: Some(target.node_id.clone()),
                        resource: pull_request_resource(&target),
                        operation_id,
                        actor_node_id: actor.node_id,
                        edit_sequence: None,
                        draft_target: None,
                        mutation,
                    },
                )
                .await
        }
        .await;
        let record = match sent {
            Ok(record) => record,
            Err(failure) if failure.is_not_started() => {
                owner
                    .document
                    .lock()
                    .expect("review document poisoned")
                    .submission_operation = None;
                return ("rejected", Some(failure.to_string()));
            }
            Err(failure) => return ("outcome_unknown", Some(failure.to_string())),
        };
        let (outcome, message) = match &record.state {
            RecoveryPhase::Confirmed { .. } => ("confirmed", None),
            RecoveryPhase::Rejected { diagnostic } => ("rejected", Some(diagnostic.clone())),
            RecoveryPhase::OutcomeUnknown { diagnostic } => {
                return ("outcome_unknown", Some(diagnostic.clone()));
            }
            _ => return ("outcome_unknown", None),
        };
        match self
            .settle_submission(owner, record, outcome == "confirmed")
            .await
        {
            Ok(()) => (outcome, message),
            Err(failure) => ("settlement_failed", Some(format!("{failure:#}"))),
        }
    }

    /// Unlock a draft whose submission has no saved result. `posted` is the user's answer. It
    /// decides only when the recovery record does not already show whether GitHub has the review.
    pub async fn recover_batched_submission(
        &self,
        id: &DocumentId,
        operation_id: String,
        posted: bool,
    ) -> Result<BatchedReviewState> {
        self.run_owned(id, move |service, owner| async move {
            let resource = {
                let document = owner.document.lock().expect("review document poisoned");
                ensure!(
                    document.submission_operation.as_deref() == Some(operation_id.as_str()),
                    "review submission recovery does not match the captured operation"
                );
                pull_request_resource(&document.target)
            };
            let record = service
                .github
                .recovery_inspect(resource.clone())
                .await?
                .filter(|record| record.capture.operation_id == operation_id);
            if let Some(record) = record {
                let posted = service.resolve_submission(&owner, &record, posted).await?;
                service.settle_submission(&owner, record, posted).await?;
            } else {
                // Another document already settled this submission.
                let _draft_write = owner.draft_write.lock().await;
                let stored = service
                    .github
                    .review_draft(resource)
                    .await?
                    .context("review draft is missing")?;
                unlock_draft(&owner, &stored)?;
            }
            let draft = owner
                .document
                .lock()
                .expect("review document poisoned")
                .draft_state()?;
            Ok(BatchedReviewState { draft })
        })
        .await
    }

    /// Give the recovery record a final state and get whether GitHub has the review.
    async fn resolve_submission(
        &self,
        owner: &RetainedReview,
        record: &RecoveryRecord,
        posted: bool,
    ) -> Result<bool> {
        let (posted, resolution) = match record.state {
            RecoveryPhase::Confirmed { .. } | RecoveryPhase::UserLinked { .. } => return Ok(true),
            RecoveryPhase::Rejected { .. } => return Ok(false),
            RecoveryPhase::UserClosedUnknown { .. } => return Ok(posted),
            RecoveryPhase::Prepared => (false, RecoveryResolution::NotDispatched),
            RecoveryPhase::DispatchPossible | RecoveryPhase::OutcomeUnknown { .. } => {
                (posted, RecoveryResolution::CloseUnknown)
            }
        };
        self.github
            .recovery_resolve(
                owner.remote.clone(),
                record.resource.clone(),
                record.capture.operation_id.clone(),
                resolution,
            )
            .await?;
        Ok(posted)
    }

    /// Save the outcome to the draft, retire the recovery record, then unlock the draft.
    /// A posted review clears only what it contained. A failed write keeps the lock.
    async fn settle_submission(
        &self,
        owner: &RetainedReview,
        record: RecoveryRecord,
        posted: bool,
    ) -> Result<()> {
        let _draft_write = owner.draft_write.lock().await;
        let submitted = record.capture.submitted.mutation;
        let stored = self
            .github
            .recovery_settle_draft_update(
                record.resource,
                record.capture.operation_id,
                move |fields: &mut DraftFields| {
                    if posted {
                        clear_submitted(fields, &submitted)?;
                    }
                    Ok(fields.clone())
                },
            )
            .await?;
        unlock_draft(owner, &stored)
    }
}

/// Show the saved draft and allow edits and another submission.
fn unlock_draft(owner: &RetainedReview, stored: &DraftFields) -> Result<()> {
    let mut document = owner.document.lock().expect("review document poisoned");
    document.adopt_authored_fields(stored)?;
    document.submission_operation = None;
    Ok(())
}

/// Build the submission result from the current document and committed draft.
fn submission_result(
    owner: &RetainedReview,
    outcome: &'static str,
    message: Option<String>,
    block: Option<ReviewSubmissionBlock>,
) -> Result<ReviewSubmissionResult> {
    let draft = owner
        .document
        .lock()
        .expect("review document poisoned")
        .draft_state()?;
    Ok(ReviewSubmissionResult {
        outcome,
        message,
        block,
        draft,
    })
}
