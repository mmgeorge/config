use std::sync::{Arc, Mutex};

use forge_buffer::identity::DocumentId;
use forge_github::recovery::{RecoveryOperation, RecoveryPhase, RecoveryRecord, RecoveryResource};
use tokio::sync::oneshot;

use super::{
    RetainedReview, ReviewRecoveryResult, ReviewService, ReviewSubmissionResult, pull_request_resource,
};
use crate::error::{Context, Result, ensure};
use crate::review::{
    OwnedDraftPatch, ReviewDraftRevision, ReviewVerdict, draft_revision,
};

#[derive(Clone, Copy)]
enum SubmissionOutcome {
    Confirmed,
    Rejected,
    ClosedUnknown,
}

enum SubmissionSource {
    Draft,
    Recovery,
}

impl SubmissionOutcome {
    fn from_phase(phase: RecoveryPhase) -> Option<(Self, Option<String>)> {
        use RecoveryPhase::{
            Confirmed, DispatchPossible, OutcomeUnknown, Prepared, Rejected, UserClosedUnknown,
            UserLinked,
        };
        match phase {
            Confirmed { .. } | UserLinked { .. } => Some((Self::Confirmed, None)),
            Rejected { diagnostic } => Some((Self::Rejected, Some(diagnostic))),
            UserClosedUnknown { diagnostic } => Some((Self::ClosedUnknown, Some(diagnostic))),
            Prepared | DispatchPossible | OutcomeUnknown { .. } => None,
        }
    }

    fn name(self) -> &'static str {
        match self {
            Self::Confirmed => "confirmed",
            Self::Rejected => "rejected",
            Self::ClosedUnknown => "closed_unknown",
        }
    }
}

impl ReviewService {
    /// Submit the saved draft with the latest summary and a verdict. Check the saved draft
    /// revision before sending and freeze the submitted fields until the attempt settles.
    pub async fn submit_batched(
        &self,
        id: &DocumentId,
        revision: ReviewDraftRevision,
        summary: String,
        verdict: ReviewVerdict,
    ) -> Result<ReviewSubmissionResult> {
        use forge_github::review_mutation::{ReviewMutationOutcome, ReviewMutationRequest};
        let job = Arc::clone(&self.job_admission)
            .try_acquire_owned()
            .context("review job admission is full")?;
        let guard = self.remote_guard(id)?;
        let service = self.clone();
        let (sender, receiver) = oneshot::channel();
        self.spawn(async move {
            let _job = job;
            let result = async {
                let (target, resource, captured) = {
                    let _publication = guard.owner.publication.lock().await;
                    let (target, captured) = {
                        let document = guard
                            .owner
                            .document
                            .lock()
                            .expect("review document poisoned");
                        let operation_id = uuid::Uuid::new_v4().to_string();
                        (
                            document.target.clone(),
                            document.capture_submission(operation_id, summary, verdict)?,
                        )
                    };
                    let resource = pull_request_resource(&target);
                    let capture = match captured {
                        Ok(capture) => capture,
                        Err(block) => {
                            return service
                                .submission_result(
                                    &guard.owner,
                                    resource,
                                    "blocked",
                                    None,
                                    None,
                                    Some(block),
                                )
                                .await;
                        }
                    };
                    // Save the capture in memory only after checking the stored draft revision.
                    let expected = revision;
                    let current = service
                        .github
                        .review_draft_update(resource.clone(), move |fields| {
                            Ok(draft_revision(fields)? == expected)
                        })
                        .await?;
                    if !current {
                        return service
                            .submission_result(
                                &guard.owner,
                                resource,
                                "conflict",
                                None,
                                None,
                                None,
                            )
                            .await;
                    }
                    guard
                        .owner
                        .document
                        .lock()
                        .expect("review document poisoned")
                        .begin_submission(&capture)?;
                    (target, resource, capture)
                };
                let operation_id = captured.operation_id;
                let outcome: Result<ReviewMutationOutcome> = async {
                    let actor = guard
                        .owner
                        .remote
                        .read_actor(target.repository.clone())
                        .await?;
                    let request = ReviewMutationRequest {
                        parent_node_id: Some(target.node_id.clone()),
                        resource: resource.clone(),
                        operation_id: operation_id.clone(),
                        actor_node_id: actor.node_id,
                        edit_sequence: Some(captured.sequence),
                        draft_target: Some("review:submission".into()),
                        mutation: captured.mutation,
                    };
                    request.validate()?;
                    guard
                        .owner
                        .remote
                        .validate_review_write(request.clone())
                        .await?;
                    Ok(guard.owner.remote.mutate_review(request).await)
                }
                .await;
                // Success clears the draft; any failure reports it and leaves the draft editable.
                let (outcome, message) = match outcome {
                    Ok(ReviewMutationOutcome::Confirmed(_)) => (SubmissionOutcome::Confirmed, None),
                    Ok(ReviewMutationOutcome::Rejected(failure))
                    | Ok(ReviewMutationOutcome::OutcomeUnknown(failure)) => {
                        (SubmissionOutcome::Rejected, Some(failure.to_string()))
                    }
                    Err(error) => (SubmissionOutcome::Rejected, Some(format!("{error:#}"))),
                };
                service
                    .settle_submission(
                        &guard.owner,
                        resource,
                        operation_id,
                        outcome,
                        message,
                        SubmissionSource::Draft,
                    )
                    .await
            }
            .await;
            drop(guard);
            let _ = sender.send(result);
        })?;
        receiver
            .await
            .context("review submission ended without a result")?
    }

    /// Resolve a retained submission and settle its stored draft.
    pub async fn recover_batched_submission(
        &self,
        id: &DocumentId,
        operation_id: String,
        resolution: forge_github::review_mutation::RecoveryResolution,
    ) -> Result<ReviewRecoveryResult> {
        let owner = self.owner(id)?;
        let (target, expected_capture) = {
            let document = owner.document.lock().expect("review document poisoned");
            ensure!(
                document.batched_operation.as_deref() == Some(operation_id.as_str()),
                "review submission recovery does not match the captured operation"
            );
            (
                document.target.clone(),
                document
                    .batched_capture
                    .clone()
                    .context("review submission capture is unavailable")?,
            )
        };
        ensure!(
            matches!(
                expected_capture,
                forge_github::review_mutation::ReviewMutation::ReviewSubmit { .. }
            ),
            "review submission capture is invalid"
        );
        let resource = pull_request_resource(&target);
        let retained = self.github.recovery_inspect(resource.clone()).await?;
        let (outcome, record) = if let Some(retained) = retained {
            ensure!(
                retained.capture.operation_id == operation_id
                    && is_batched_submission(&retained),
                "review submission recovery belongs to another operation"
            );
            ensure!(
                retained.capture.submitted.mutation == expected_capture,
                "review submission recovery differs from the durable capture"
            );
            let record = self
                .github
                .recovery_resolve(
                    owner.remote.clone(),
                    resource.clone(),
                    operation_id.clone(),
                    resolution,
                )
                .await?;
            let (outcome, _) = SubmissionOutcome::from_phase(record.state)
                .context("review submission recovery remains unresolved")?;
            (outcome, SubmissionSource::Recovery)
        } else {
            ensure!(
                matches!(
                    resolution,
                    forge_github::review_mutation::RecoveryResolution::NotDispatched
                        | forge_github::review_mutation::RecoveryResolution::CloseUnknown
                ),
                "missing review submission record requires an explicit rejected or close-unknown decision"
            );
            let outcome = if matches!(
                resolution,
                forge_github::review_mutation::RecoveryResolution::CloseUnknown
            ) {
                SubmissionOutcome::ClosedUnknown
            } else {
                SubmissionOutcome::Rejected
            };
            (outcome, SubmissionSource::Draft)
        };
        let submission = self
            .settle_submission(
                &owner,
                resource,
                operation_id,
                outcome,
                None,
                record,
            )
            .await?;
        Ok(ReviewRecoveryResult {
            submission,
            fresh_required: matches!(outcome, SubmissionOutcome::ClosedUnknown),
        })
    }

    /// Finish applying the result of an earlier attempt to the draft.
    pub(super) async fn resume_submission_settlement(
        &self,
        owner: &Arc<RetainedReview>,
        resource: RecoveryResource,
    ) -> Result<()> {
        let record = self.github.recovery_inspect(resource.clone()).await?;
        let (retained, running) = {
            let document = owner.document.lock().expect("review document poisoned");
            (
                document.batched_operation.clone(),
                document.submission_running,
            )
        };
        if running {
            return Ok(());
        }
        if let Some(retained_id) = &retained
            && record
                .as_ref()
                .map(|record| record.capture.operation_id.as_str())
                != Some(retained_id.as_str())
        {
            return self
                .clear_orphaned_submission(owner, resource, retained_id.clone())
                .await;
        }
        let Some(record) = record else {
            return Ok(());
        };
        if !is_batched_submission(&record) {
            return Ok(());
        }
        let Some((outcome, message)) = SubmissionOutcome::from_phase(record.state) else {
            return Ok(());
        };
        let operation_id = record.capture.operation_id;
        if retained.is_some() {
            self.settle_submission(
                owner,
                resource,
                operation_id,
                outcome,
                message,
                SubmissionSource::Recovery,
            )
            .await?;
        } else {
            let settled = operation_id.clone();
            self.github
                .recovery_acknowledge_settled(
                    resource,
                    operation_id,
                    move |fields: &crate::draft::DraftFields| {
                        Ok(fields.review.submission_operation() != Some(settled.as_str()))
                    },
                )
                .await?;
        }
        Ok(())
    }

    /// Unfreeze a stored capture whose recovery record is absent. Older releases saved a
    /// matching record before sending and retired it after applying the result to the draft.
    async fn clear_orphaned_submission(
        &self,
        owner: &Arc<RetainedReview>,
        resource: RecoveryResource,
        operation_id: String,
    ) -> Result<()> {
        let _publication = owner.publication.lock().await;
        let revision = self
            .github
            .review_draft_update(resource, move |fields: &mut crate::draft::DraftFields| {
                fields.review.clear_submission(&operation_id);
                draft_revision(fields).map_err(Into::into)
            })
            .await?;
        let mut document = owner.document.lock().expect("review document poisoned");
        document.settle_batched_submission(false)?;
        document.authored_revision = Some(revision);
        Ok(())
    }

    /// Apply the result to the saved draft, retire its recovery record, then update the editor.
    async fn settle_submission(
        &self,
        owner: &RetainedReview,
        resource: RecoveryResource,
        operation_id: String,
        outcome: SubmissionOutcome,
        message: Option<String>,
        source: SubmissionSource,
    ) -> Result<ReviewSubmissionResult> {
        let confirmed = matches!(outcome, SubmissionOutcome::Confirmed);
        let failure = {
            let _publication = owner.publication.lock().await;
            let patch = owner
                .document
                .lock()
                .expect("review document poisoned")
                .settled_authored_patch(confirmed)?;
            let written = self
                .write_settled_draft(&resource, &operation_id, source, patch)
                .await;
            let mut document = owner.document.lock().expect("review document poisoned");
            match written {
                Ok(revision) => {
                    document.settle_batched_submission(confirmed)?;
                    document.authored_revision = Some(revision);
                    if matches!(outcome, SubmissionOutcome::ClosedUnknown) {
                        document.submission_fresh_required = true;
                    }
                    None
                }
                Err(failure) => {
                    document.submission_running = false;
                    Some(format!("{failure:#}"))
                }
            }
        };
        let (name, operation, message) = match failure {
            Some(failure) => ("settlement_failed", Some(operation_id), Some(failure)),
            None => (outcome.name(), None, message),
        };
        self.submission_result(owner, resource, name, operation, message, None)
            .await
    }

    async fn write_settled_draft(
        &self,
        resource: &RecoveryResource,
        operation_id: &str,
        source: SubmissionSource,
        patch: OwnedDraftPatch,
    ) -> Result<ReviewDraftRevision> {
        let apply = move |fields: &mut crate::draft::DraftFields| {
            patch.apply(fields)?;
            draft_revision(fields).map_err(Into::into)
        };
        if matches!(source, SubmissionSource::Draft) {
            return Ok(self
                .github
                .review_draft_update(resource.clone(), apply)
                .await?);
        }
        let revision = Arc::new(Mutex::new(None));
        let written = Arc::clone(&revision);
        self.github
            .recovery_settle_draft_update(
                resource.clone(),
                operation_id.to_owned(),
                move |fields, _| {
                    let revision = apply(fields)?;
                    *written.lock().expect("settled revision poisoned") = Some(revision);
                    Ok(())
                },
            )
            .await?;
        revision
            .lock()
            .expect("settled revision poisoned")
            .take()
            .context("settled draft revision is missing")
    }

    /// Build the submission result from the current document and committed draft.
    async fn submission_result(
        &self,
        owner: &RetainedReview,
        resource: RecoveryResource,
        outcome: &str,
        operation_id: Option<String>,
        message: Option<String>,
        block: Option<crate::review::ReviewSubmissionBlock>,
    ) -> Result<ReviewSubmissionResult> {
        let draft = self.load_draft_state(owner, resource).await?;
        let document = owner.document.lock().expect("review document poisoned");
        Ok(ReviewSubmissionResult {
            snapshot: document.snapshot()?,
            mode: document.mode,
            viewed_file: document.viewed_file.complete().cloned().collect(),
            outcome: outcome.into(),
            operation_id,
            message,
            block,
            draft,
        })
    }
}

fn is_batched_submission(record: &RecoveryRecord) -> bool {
    record.capture.operation == RecoveryOperation::ReviewSubmit
        && record.capture.submitted.draft_target.as_deref() == Some("review:submission")
}
