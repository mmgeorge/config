//! Validate queued input against the exact task or question authority that created it.

use super::InputPurpose;

/// Revalidate input purpose without retargeting a stale input to the latest workflow.
pub(crate) fn input_purpose_is_current(
    tasks: &crate::session::tasks::SessionTaskController,
    questions: &crate::session::questions::QuestionController,
    purpose: &InputPurpose,
    root: &std::path::Path,
    session: &str,
) -> Result<bool, InputAuthorityError> {
    let (revision, may_wait) = match purpose {
        InputPurpose::User | InputPurpose::Compact => return Ok(true),
        InputPurpose::ChildResults { .. } => {
            return questions
                .snapshot()
                .map(|snapshot| !snapshot.required_pending())
                .map_err(InputAuthorityError::Questions);
        }
        // The active owner's pending inbox authorizes check results before dispatch.
        InputPurpose::CheckResult { .. } => return Ok(false),
        InputPurpose::Clarification { target } => {
            return crate::session::input_target::is_current(root, session, target, true)
                .map_err(InputAuthorityError::Questions);
        }
        InputPurpose::ExplicitQuestionContinuation { exchange } => {
            return questions
                .workflow_continuation_is_current(exchange)
                .map_err(InputAuthorityError::Questions);
        }
        InputPurpose::QuestionContinuation { exchange_id } => {
            return Ok(tasks
                .current()
                .map_err(InputAuthorityError::Task)?
                .is_none()
                && questions
                    .chat_continuation_is_current(exchange_id)
                    .map_err(InputAuthorityError::Questions)?
                && questions
                    .snapshot()
                    .map_err(InputAuthorityError::Questions)?
                    .questions
                    .iter()
                    .any(|question| {
                        question.exchange_id == *exchange_id
                            && question.requirement
                                == crate::session::questions::QuestionRequirement::Required
                            && !matches!(
                                question.resolution,
                                crate::session::questions::QuestionResolution::Retired { .. }
                            )
                    }));
        }
        InputPurpose::Question {
            question_id,
            content_revision,
            task_id,
            reply,
            additional_replies,
            ..
        } => {
            use crate::session::questions::{ReplyContext, ReplyDisposition};
            if question_id.as_str() != reply.question_id
                || content_revision.is_some_and(|revision| revision != reply.revision)
            {
                return Ok(false);
            }
            let task = tasks.current().map_err(InputAuthorityError::Task)?;
            let disposition = questions
                .reply_disposition(
                    task_id.as_deref(),
                    std::iter::once(reply).chain(additional_replies),
                    ReplyContext::Direct {
                        task: task.as_ref(),
                        active_exchange: None,
                    },
                )
                .map_err(InputAuthorityError::Questions)?;
            return Ok(disposition == ReplyDisposition::StartTurn);
        }
        InputPurpose::TaskNotice { revision } | InputPurpose::TaskEntry { revision, .. } => {
            (revision, true)
        }
        InputPurpose::TaskContinuation { revision, .. } => (revision, false),
    };
    Ok(tasks
        .current()
        .map_err(InputAuthorityError::Task)?
        .is_some_and(|task| {
            &task.revision == revision
                && match purpose {
                    InputPurpose::TaskContinuation {
                        id,
                        completed_turn_id,
                        ..
                    } => {
                        task.entry_accepted() && task.turn.as_ref().is_some_and(|turn| {
                            &turn.id == completed_turn_id
                                && turn.continuation.as_ref().is_some_and(|input| {
                                    &input.id == id
                                        && input.delivery
                                            != crate::session::tasks::TaskInputDelivery::Cancelled
                                })
                        })
                    }
                    InputPurpose::TaskNotice { .. } | InputPurpose::TaskEntry { .. } => true,
                    InputPurpose::Clarification { .. }
                    | InputPurpose::User
                    | InputPurpose::Compact
                    | InputPurpose::CheckResult { .. }
                    | InputPurpose::ChildResults { .. }
                    | InputPurpose::Question { .. }
                    | InputPurpose::QuestionContinuation { .. }
                    | InputPurpose::ExplicitQuestionContinuation { .. } => {
                        unreachable!("non-task input returned before task authority validation")
                    }
                }
                && (task.status() == crate::session::tasks::TaskStatus::Running
                    || may_wait && task.status() == crate::session::tasks::TaskStatus::Waiting)
        }))
}

/// Distinguish unavailable task authority from unavailable question authority.
#[derive(Debug, thiserror::Error)]
pub(crate) enum InputAuthorityError {
    /// Existing task storage could not supply its committed authority.
    #[error("input task authority is unavailable")]
    Task(#[source] crate::error::HarnessError),
    /// Existing question storage could not supply its committed authority.
    #[error("input question authority is unavailable")]
    Questions(#[source] crate::error::HarnessError),
}
