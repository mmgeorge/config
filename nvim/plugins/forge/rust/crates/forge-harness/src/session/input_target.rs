//! Check whether a selected clarification target still owns its question.

use super::command::InputSubmissionTarget;

/// Validate a persisted clarification source without selecting another current question.
pub(crate) fn is_current(
    root: &std::path::Path,
    session: &str,
    target: &InputSubmissionTarget,
) -> crate::error::Result<bool> {
    let store = crate::history::ReadStore::current(root)?;
    Ok(match target {
        InputSubmissionTarget::PlanReview {
            id,
            set_id,
            question_id,
        } => {
            let Some(plan) = store.load_plan(id.as_str())? else {
                return Ok(false);
            };
            plan.session_id == session
                && plan.state == crate::plan::PlanState::AwaitingReview
                && plan.review.as_ref().is_some_and(|review| {
                    plan.review_digest.as_deref() == Some(review.review_digest.as_str())
                        && review.elicitation.question_set.id == set_id.as_str()
                        && review.elicitation.question(question_id.as_str()).is_some()
                })
        }
        InputSubmissionTarget::Chat
        | InputSubmissionTarget::StatusDiff { .. }
        | InputSubmissionTarget::Question { .. } => false,
    })
}
