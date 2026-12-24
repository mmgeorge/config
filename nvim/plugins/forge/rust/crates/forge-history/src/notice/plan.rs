use super::{NoticeKind, NoticeLocation, NoticeRowWrite, PlanNotice, insert_row};
use std::path::Path;

use crate::artifact::record::{ArtifactId, artifact_get, artifact_put};
use crate::objects::ObjectStore;
use crate::{Context, Result};
use rusqlite::Connection;
use serde::{Deserialize, Serialize};
/// Save the exact review discussion associated with a displayed plan revision.
#[derive(Deserialize, Serialize)]
pub struct PlanReviewDetail {
    pub overall_comment: Option<String>,
    pub annotation: Vec<forge_plan::PlanAnnotation>,
    /// Keep the exact patch the provider submitted for this revision.
    pub artifact: Option<forge_exchange::ArtifactChange>,
    /// Exact resolved comments captured when this revision was submitted.
    #[serde(default)]
    pub resolution: Option<forge_exchange::PlanCommentResolution>,
}

impl PlanReviewDetail {
    /// Format the saved overall comment and annotations in their authored order.
    pub fn markdown(&self) -> String {
        self.overall_comment
            .iter()
            .cloned()
            .chain(
                self.annotation
                    .iter()
                    .chain(
                        self.resolution
                            .iter()
                            .flat_map(|resolution| &resolution.annotation),
                    )
                    .map(|annotation| format!("{}\n{}", annotation.label, annotation.body)),
            )
            .collect::<Vec<_>>()
            .join("\n\n")
    }
}

/// Read the immutable review discussion referenced by the selected plan notice.
pub fn read_plan_review(
    connection: &Connection,
    objects: &ObjectStore,
    id: ArtifactId,
) -> Result<PlanReviewDetail> {
    let artifact = artifact_get(connection, id)?
        .with_context(|| format!("plan notice has no review artifact {id}"))?;
    Ok(serde_json::from_slice(&artifact.read(objects, None)?)?)
}

/// Write a lifecycle notice addressed by plan revision and lifecycle record identity.
pub fn record_plan_row(
    connection: &Connection,
    data_root: &Path,
    turn_id: Option<i64>,
    title: &str,
    event: &forge_plan::PlanLifecycleRecord,
    submission: Option<&forge_exchange::PlanSubmissionNodes>,
) -> Result<()> {
    let artifact = submission.map(|nodes| &nodes.artifact);
    let resolution = submission.and_then(|nodes| nodes.resolution.as_ref());
    use forge_plan::PlanLifecycleKind;
    let activity = match event.kind {
        PlanLifecycleKind::Created | PlanLifecycleKind::RevisionCreated => PlanNotice::Submitted,
        PlanLifecycleKind::ChangesRequested => PlanNotice::RevisionRequested,
        PlanLifecycleKind::Accepted => PlanNotice::Accepted,
        PlanLifecycleKind::Cancelled => PlanNotice::Rejected,
        PlanLifecycleKind::RevisionStopped => PlanNotice::RevisionStopped,
        PlanLifecycleKind::QuestionAsked => PlanNotice::QuestionAsked,
        PlanLifecycleKind::QuestionAnswered => PlanNotice::QuestionAnswered,
        PlanLifecycleKind::QuestionWithdrawn => PlanNotice::QuestionWithdrawn,
    };
    let location = if let Some(anchor) = &event.anchor {
        NoticeLocation::Exchange {
            session_id: &event.session_id,
            exchange_id: crate::identity::row_id(&anchor.exchange_id)?,
            turn_id,
        }
    } else {
        NoticeLocation::Session(&event.session_id)
    };
    let review = if event.overall_comment.is_some()
        || !event.annotation.is_empty()
        || submission.is_some()
        || resolution.is_some()
    {
        let detail = PlanReviewDetail {
            overall_comment: event.overall_comment.clone(),
            annotation: event.annotation.clone(),
            artifact: artifact.cloned(),
            resolution: resolution.cloned(),
        };
        let objects = crate::objects::open(data_root)?;
        Some(artifact_put(connection, &objects, &serde_json::to_vec(&detail)?)?.id)
    } else {
        None
    };
    let label = match activity {
        PlanNotice::Submitted => "Plan submitted",
        PlanNotice::RevisionRequested => "Plan revision requested",
        PlanNotice::Accepted => "Plan accepted",
        PlanNotice::Rejected => "Plan rejected",
        PlanNotice::RevisionStopped => "Plan revision stopped",
        PlanNotice::QuestionAsked => "Plan question asked",
        PlanNotice::QuestionAnswered => "Plan question answered",
        PlanNotice::QuestionWithdrawn => "Plan question withdrawn",
    };
    let detail = forge_protocol::codec::to_string(event)?;
    insert_row(
        connection,
        NoticeRowWrite {
            location,
            item_id: Some(&event.id),
            detail_json: Some(&detail),
            display_at_ms: event.created_at_ms,
            heading: &format!("{label}: {title} · revision {}", event.model_revision),
            body: None,
            kind: NoticeKind::Plan {
                activity,
                plan_id: event.plan_id.clone(),
                revision: event.model_revision,
                review,
            },
        },
    )?;
    Ok(())
}

/// Write the saved notice for an amendment submitted from a particular turn.
pub fn record_amendment_row(
    connection: &Connection,
    data_root: &Path,
    session_id: &str,
    revision: &u32,
    amendment: &crate::plan::PlanAmendmentHistory<'_>,
) -> Result<()> {
    let anchor = amendment
        .lifecycle
        .anchor
        .as_ref()
        .context("amendment notice requires an exchange")?;
    let declaration = amendment
        .artifact
        .declaration
        .as_ref()
        .context("amendment has no declaration revision")?;
    let detail = PlanReviewDetail {
        overall_comment: None,
        annotation: Vec::new(),
        artifact: Some(amendment.artifact.clone()),
        resolution: None,
    };
    let objects = crate::objects::open(data_root)?;
    let review = artifact_put(connection, &objects, &serde_json::to_vec(&detail)?)?;
    let item_id = format!("plan-amendment:{}:{revision}", declaration.plan_id);
    insert_row(
        connection,
        NoticeRowWrite {
            location: NoticeLocation::invocation(session_id, &anchor.exchange_id, amendment.turn_id)?,
            item_id: Some(&item_id),
            detail_json: None,
            display_at_ms: amendment.lifecycle.occurred_at_ms,
            heading: &format!("Plan revision requested · revision {revision}"),
            body: None,
            kind: NoticeKind::Plan {
                activity: PlanNotice::Submitted,
                plan_id: declaration.plan_id.clone(),
                revision: *revision,
                review: Some(review.id),
            },
        },
    )?;
    Ok(())
}
