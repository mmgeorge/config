//! Decide where a committed answer may travel without starting work after Stop.

use super::{QuestionController, QuestionId, QuestionResolution};
use crate::session::tasks::{Task, TaskStatus};

/// Describe the destination whose eligibility the caller is checking.
#[derive(Clone, Copy)]
pub(crate) enum ReplyContext<'a> {
    /// Determine whether the reply must run before automatic work.
    Readiness,
    /// Recheck the selected reply just before dispatch on its captured route.
    Claimed { task: Option<&'a Task> },
    /// Start or steer an independently admitted reply.
    Direct {
        task: Option<&'a Task>,
        active_exchange: Option<&'a str>,
    },
    /// Carry an answer with a request that already has its own authority.
    Opening {
        task: Option<&'a Task>,
        permit: Option<&'a crate::session::tasks::TaskPermit>,
    },
}

/// Route the entire batch together under its original task identity.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(crate) enum ReplyDisposition {
    ReturnToWaitingTool,
    Steer,
    StartTurn,
    IncludeWithTurn,
    Hold,
    Retire,
}

/// Validate all reply revisions against one resident snapshot before selecting a destination.
pub(super) fn disposition<'a>(
    controller: &QuestionController,
    owner: Option<&str>,
    replies: impl Iterator<Item = &'a forge_provider_api::QuestionReply>,
    context: ReplyContext<'_>,
) -> crate::error::Result<ReplyDisposition> {
    use ReplyDisposition::*;

    if let Some(owner) = owner {
        let task = match context {
            ReplyContext::Readiness => None,
            ReplyContext::Claimed { task }
            | ReplyContext::Direct { task, .. }
            | ReplyContext::Opening { task, .. } => {
                let Some(task) = task.filter(|task| task.id.as_str() == owner) else {
                    return Ok(Retire);
                };
                Some(task)
            }
        };
        if task
            .is_some_and(|task| !matches!(task.status(), TaskStatus::Running | TaskStatus::Waiting))
        {
            return Ok(Hold);
        }
        if let ReplyContext::Opening { permit, .. } = context
            && permit.is_none_or(|permit| permit.task_id().as_str() != owner)
        {
            return Ok(Hold);
        }
    }

    // Wait settlement acquires the registry before the runtime lock.
    let waiting = controller
        .waiting
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    let resident = controller
        .owner
        .committed
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    let runtime = controller
        .runtime
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    let mut stopped = false;
    for reply in replies {
        let id = QuestionId::try_from(reply.question_id.clone())?;
        let Some(&index) = resident.by_id.get(&id) else {
            return Ok(Retire);
        };
        let question = &resident.snapshot.questions[index];
        if question.content.revision != reply.revision
            || question.task_id.as_deref() != owner
            || matches!(question.resolution, QuestionResolution::Retired { .. })
        {
            return Ok(Retire);
        }
        if waiting.contains(&id) {
            return Ok(ReturnToWaitingTool);
        }
        if runtime.cancelled_exchanges.contains(&question.exchange_id) {
            stopped = true;
            if let ReplyContext::Direct {
                active_exchange: Some(active),
                ..
            } = context
                && active == question.exchange_id
            {
                return Ok(Hold);
            }
        }
    }
    Ok(match context {
        ReplyContext::Claimed { .. } | ReplyContext::Opening { .. } => IncludeWithTurn,
        ReplyContext::Direct {
            active_exchange: Some(_),
            ..
        } => Steer,
        ReplyContext::Readiness
        | ReplyContext::Direct {
            active_exchange: None,
            ..
        } => {
            if stopped {
                Hold
            } else {
                StartTurn
            }
        }
    })
}
