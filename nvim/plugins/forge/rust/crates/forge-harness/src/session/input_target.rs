//! Check whether a selected clarification target still owns its question.

use super::command::InputSubmissionTarget;

/// Validate a persisted clarification source without selecting another current question.
pub(crate) fn is_current(
    root: &std::path::Path,
    session: &str,
    target: &InputSubmissionTarget,
    allow_started: bool,
) -> crate::error::Result<bool> {
    let store = crate::history::ReadStore::current(root)?;
    let valid = |questions: &crate::session::planning::PlanElicitation,
                 set: &str,
                 revision: u32,
                 question: &str| {
        questions.question_set.id == set
            && questions.question(question).is_some()
            && (questions.revision == revision
                || allow_started
                    && revision.checked_add(1) == Some(questions.revision)
                    && questions.clarification_active
                    && questions
                        .current_question()
                        .is_some_and(|current| current.id == question))
    };
    Ok(match target {
        InputSubmissionTarget::Interaction {
            id,
            set_id,
            revision,
            question_id,
        } => {
            let Some(exchange) = store.load_exchange(id.as_str())? else {
                return Ok(false);
            };
            exchange.session_id == session
                && (store
                    .latest_exchange(session)?
                    .is_some_and(|latest| latest.id == exchange.id)
                    || allow_started
                        && exchange.elicitation().is_some_and(|questions| {
                            questions.clarification_active
                                && revision.get().checked_add(1) == Some(questions.revision)
                        }))
                && exchange.elicitation().is_some_and(|questions| {
                    valid(
                        questions,
                        set_id.as_str(),
                        revision.get(),
                        question_id.as_str(),
                    )
                })
        }
        InputSubmissionTarget::Plan {
            id,
            set_id,
            revision,
            question_id,
        } => {
            let Some(plan) = store.load_plan(id.as_str())? else {
                return Ok(false);
            };
            plan.session_id == session
                && plan.state == crate::session::planning::PlanState::AwaitingInput
                && store.load_active_task(session)?.is_some_and(|task| {
                    matches!(&task.workflow,
                    crate::session::tasks::WorkflowSnapshot::Plan { plan } if plan.artifact.id == id.as_str())
                })
                && plan.elicitation.as_ref().is_some_and(|questions| {
                    valid(
                        questions,
                        set_id.as_str(),
                        revision.get(),
                        question_id.as_str(),
                    )
                })
        }
        InputSubmissionTarget::PlanReview {
            id,
            set_id,
            revision,
            question_id,
        } => {
            let Some(plan) = store.load_plan(id.as_str())? else {
                return Ok(false);
            };
            plan.session_id == session
                && plan.state == crate::session::planning::PlanState::AwaitingReview
                && plan.review.as_ref().is_some_and(|review| {
                    plan.review_digest.as_deref() == Some(review.review_digest.as_str())
                        && valid(
                            &review.elicitation,
                            set_id.as_str(),
                            revision.get(),
                            question_id.as_str(),
                        )
                })
        }
        InputSubmissionTarget::Chat
        | InputSubmissionTarget::StatusDiff { .. }
        | InputSubmissionTarget::Question { .. } => false,
    })
}
