use super::{
    DraftOwner, OwnedDraftPatch, RetainedReview, ReviewSaveResult, ReviewService,
    ReviewSnapshot, SaveGroup, pull_request_resource, snapshot,
};
use crate::error::{Context, GithubViewError, Result, ensure};
use forge_github::pull_request::{PullRequestOutcome, PullRequestResult};
use std::sync::Arc;

/// Saves one field group through the durable mutation queue before admitting another group.
pub(super) async fn save_fields(
    service: &ReviewService,
    owner: &RetainedReview,
    group: SaveGroup,
    actor: &forge_github::remote::RemoteActor,
) -> Result<ReviewSaveResult> {
    use forge_github::recovery::RecoveryPhase;
    use forge_github::review_mutation::{ReviewMutation, ReviewMutationRequest};
    let operation_id = uuid::Uuid::new_v4().to_string();
    let (resource, captured) = {
        let mut document = owner.document.lock().expect("review document poisoned");
        let sequence = match &group {
            SaveGroup::Field(edit) => edit.sequence.0,
            SaveGroup::Header | SaveGroup::Reviewers => document
                .snapshot()?
                .field
                .iter()
                .map(|field| field.sequence.0)
                .max()
                .unwrap_or(0),
        };
        let group = match group {
            SaveGroup::Field(edit) if edit.region.0 == "reviewers" => {
                document.capture_draft(vec![edit])?;
                SaveGroup::Reviewers
            }
            SaveGroup::Header | SaveGroup::Field(_) | SaveGroup::Reviewers => group,
        };
        if matches!(group, SaveGroup::Reviewers) {
            crate::review::reviewer::validate_reviewers(&document, &actor.login)?;
        }
        (
            pull_request_resource(&document.target),
            document
                .begin_save(operation_id.clone(), group)?
                .map(|mutation| {
                    (
                        document.target.node_id.clone(),
                        mutation,
                        sequence,
                        crate::review::reviewer::submitted_fields(&document),
                    )
                }),
        )
    };
    let Some((node_id, mutation, sequence, submitted)) = captured else {
        let _draft_write = owner.draft_write.lock().await;
        service.write_published_draft(owner, resource).await?;
        return Ok(ReviewSaveResult {
            snapshot: owner
                .document
                .lock()
                .expect("review document poisoned")
                .snapshot()?,
            remote: None,
        });
    };
    // Read live values before the durable write begins, so a conflict or missing metadata
    // refuses the save while the draft still names every edit.
    let validated = match &mutation {
        ReviewMutation::HeaderEdit { edit } => owner
            .remote
            .validate_header(resource.repository.clone(), resource.number, edit.clone())
            .await
            .map_err(forge_github::error::GithubError::from),
        _ => Ok(()),
    };
    let mut draft_writable = true;
    let ready = match validated {
        Ok(()) => {
            let _draft_write = owner.draft_write.lock().await;
            let written = service.write_published_draft(owner, resource.clone()).await;
            draft_writable = written.is_ok();
            written.map_err(forge_github::error::GithubError::from)
        }
        Err(failure) => Err(failure),
    };
    let dispatched = ready.is_ok();
    let outcome = match ready {
        Ok(()) => {
            service.github
                .review_mutation(
                    owner.remote.clone(),
                    ReviewMutationRequest {
                        parent_node_id: Some(node_id),
                        resource: resource.clone(),
                        operation_id: operation_id.clone(),
                        actor_node_id: actor.node_id.clone(),
                        edit_sequence: Some(sequence),
                        draft_target: Some("pr:fields".into()),
                        mutation,
                    },
                )
                .await
        }
        Err(failure) => Err(failure),
    };
    let remote_result = match &outcome {
        Ok(record) => PullRequestResult::from_field_receipt(&record.state),
        Err(failure) => PullRequestResult {
            outcome: if !dispatched || failure.is_not_started() {
                PullRequestOutcome::Rejected
            } else {
                PullRequestOutcome::OutcomeUnknown
            },
            message: Some(failure.to_string()),
        },
    };
    let settled = async {
        let _draft_write = owner.draft_write.lock().await;
        let outcome = match outcome {
            Err(error) if remote_result.outcome == PullRequestOutcome::Rejected => {
                let draft = {
                    let mut document = owner.document.lock().expect("review document poisoned");
                    document.complete_save(Some(&remote_result))?;
                    draft_writable
                        .then(|| crate::review::draft::owned_patch(&document, DraftOwner::Published))
                        .transpose()?
                };
                if let Some(draft) = draft {
                    service.write_draft_patch(resource.clone(), draft)
                        .await
                        .map_err(|error| forge_github::service::not_started(error.into()))?;
                }
                return Err(forge_github::service::not_started(error).into());
            }
            outcome => outcome,
        };
        // GitHub can refuse a later step after applying an earlier one, such as removing a reviewer.
        // Retain the capture until reconciliation observes each field independently.
        if let Ok(record) = &outcome
            && matches!(record.state, RecoveryPhase::Rejected { .. })
            && !record.confirmed_steps.is_empty()
        {
            let mut document = owner.document.lock().expect("review document poisoned");
            document.complete_save(None)?;
            return Ok(ReviewSaveResult {
                snapshot: document.snapshot()?,
                remote: Some(remote_result),
            });
        }
        if let Ok(record) = &outcome
            && matches!(
                record.state,
                RecoveryPhase::Confirmed { .. } | RecoveryPhase::Rejected { .. }
            )
        {
            let mut snapshot = owner
                .document
                .lock()
                .expect("review document poisoned")
                .snapshot()?;
            if matches!(record.state, RecoveryPhase::Confirmed { .. }) {
                for field in &mut snapshot.field {
                    let submitted = submitted.get(&field.region.0);
                    if let Some(submitted) = submitted {
                        field.baseline = submitted.clone();
                        field.dirty = field.text != *submitted;
                        field.uncertain = false;
                    }
                }
            }
            snapshot.saving = false;
            snapshot.uncertain = false;
            let patch = OwnedDraftPatch::settled_fields(&resource, snapshot)?;
            service.settle_draft_patch(resource, operation_id, patch)
                .await?;
        }
        let mut document = owner.document.lock().expect("review document poisoned");
        document.complete_save(Some(&remote_result))?;
        outcome?;
        Ok::<_, GithubViewError>(ReviewSaveResult {
            snapshot: document.snapshot()?,
            remote: Some(remote_result),
        })
    }
    .await;
    if settled.is_err() {
        let _ = owner
            .document
            .lock()
            .expect("review document poisoned")
            .complete_save(None);
    }
    settled
}

pub(super) async fn reconcile(
    service: ReviewService,
    owner: Arc<RetainedReview>,
) -> Result<ReviewSnapshot> {
    let (target, operation_id, reviewers) = {
        let document = owner.document.lock().expect("review document poisoned");
        let snapshot = document.snapshot()?;
        ensure!(snapshot.uncertain, "review document has no uncertain save");
        if document.pending_operation.is_none()
            && snapshot.field.iter().all(|field| !field.uncertain)
        {
            return Ok(snapshot);
        }
        let submitted = crate::review::reviewer::submitted_fields(&document);
        (
            document.target.clone(),
            document
                .pending_operation
                .clone()
                .context("uncertain PR capture lacks operation identity")?,
            submitted.contains_key("reviewers"),
        )
    };
    let resource = pull_request_resource(&target);
    let mut recovery = service
        .github
        .recovery_inspect(resource.clone())
        .await?
        .filter(|record| {
            record.capture.operation
                == if reviewers {
                    forge_github::recovery::RecoveryOperation::ReviewerSet
                } else {
                    forge_github::recovery::RecoveryOperation::PullRequestEdit
                }
        });
    ensure!(
        recovery
            .as_ref()
            .is_none_or(|record| record.capture.operation_id == operation_id),
        "PR recovery record belongs to another captured operation"
    );
    let remote_fields = if reviewers {
        let page = owner
            .remote
            .read_review(forge_github::review_api::ReviewReadRequest {
                repository: resource.repository.clone(),
                number: resource.number,
                view: forge_github::review_api::ReviewSection::RequestedReviewers,
                cursor: None,
            })
            .await?;
        let Some(forge_github::review_api::ReviewRecord::RequestedReviewers(record)) =
            page.records.into_iter().next()
        else {
            crate::error::bail!("requested reviewer observation is missing");
        };
        let detail = snapshot::reviewer_details(record)?;
        let reviewer_text = crate::review::reviewer::reconcile_reviewer_text(&owner
            .document
            .lock()
            .expect("review document poisoned"), &detail)?;
        std::collections::BTreeMap::from([("reviewers".into(), reviewer_text)])
    } else {
        let values = owner
            .remote
            .read_header(
                target.repository.clone(),
                target.number,
                Some(target.node_id.clone()),
            )
            .await?;
        owner
            .document
            .lock()
            .expect("review document poisoned")
            .reconcile_header_values(values)?
    };
    if let Some(record) = &recovery
        && matches!(
            record.state,
            forge_github::recovery::RecoveryPhase::DispatchPossible
                | forge_github::recovery::RecoveryPhase::OutcomeUnknown { .. }
        )
    {
        recovery = Some(
            service
                .github
                .recovery_resolve(
                    owner.remote.clone(),
                    resource.clone(),
                    record.capture.operation_id.clone(),
                    forge_github::review_mutation::RecoveryResolution::CloseUnknown,
                )
                .await?,
        );
    }
    let _draft_write = owner.draft_write.lock().await;
    let record = recovery.context("captured PR recovery record is unavailable")?;
    ensure!(
        record.state.is_terminal(),
        "captured PR operation has no verified terminal result"
    );
    let draft = crate::review::restore::reconciled_draft(&owner
        .document
        .lock()
        .expect("review document poisoned"),
            &remote_fields,
            matches!(
                record.state,
                forge_github::recovery::RecoveryPhase::Confirmed { .. }
                    | forge_github::recovery::RecoveryPhase::UserLinked { .. }
            ),
        )?;
    service
        .settle_draft_patch(resource, record.capture.operation_id, draft)
        .await?;
    let mut document = owner.document.lock().expect("review document poisoned");
    document.reconcile(remote_fields)?;
    document.snapshot()
}
