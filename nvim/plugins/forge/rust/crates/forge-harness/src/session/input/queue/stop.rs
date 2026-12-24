//! Decide what Stop leaves in the live input queue.

use std::sync::Arc;

use crate::{
    error::{Context, Result},
    session::provider::submission::{SubmissionStatus, SubmissionStore},
};

use super::super::{
    InputIntent, InputKind, InputRoute, InputStatus, InputUpdate, StopDisposition,
    mutation::QueueMutation,
};

/// Discard drafts Stop owns, preserving an unclaimed direct prompt in an idle session.
pub(super) fn discard_queued(
    mutation: &mut QueueMutation<'_>,
    update: &mut InputUpdate,
    had_active_work: bool,
) {
    for index in (0..mutation.messages().len()).rev() {
        let message = &mutation.messages()[index];
        if message.kind.is_composer_input()
            && message.status() == InputStatus::Queued
            && (had_active_work || !message.is_direct_prompt())
        {
            update.removed.push(mutation.remove(index).id.as_str().to_owned());
        }
    }
}

/// Retire unaccepted task sends so the paused task can schedule a fresh input on resume.
pub(super) fn retire_task_inputs(
    mutation: &mut QueueMutation<'_>,
    update: &mut InputUpdate,
    submissions: &Arc<SubmissionStore>,
) -> Result<()> {
    let mut stopped = Vec::new();
    for (index, message) in mutation.messages().iter().enumerate() {
        if !matches!(
            message.kind,
            InputKind::TaskEntry { .. } | InputKind::TaskContinuation { .. }
        ) || message.status() != InputStatus::Sending
        {
            continue;
        }
        let Some(id) = message.submission_id() else {
            continue;
        };
        let record = submissions.submission(id)?.retire_for_stop()?;
        if !matches!(record.send_state, SubmissionStatus::Accepted { .. }) {
            stopped.push(index);
        }
    }
    for index in stopped.into_iter().rev() {
        update.removed.push(mutation.remove(index).id.as_str().to_owned());
    }
    update.removed.reverse();
    Ok(())
}

/// Keep handed-off input in its exchange and return provably unsent input to the queue.
pub(super) fn retire_composer_inputs(
    mutation: &mut QueueMutation<'_>,
    update: &mut InputUpdate,
    submissions: &Arc<SubmissionStore>,
    discard_queued: bool,
) -> Result<()> {
    let mut removed = Vec::new();
    for index in 0..mutation.messages().len() {
        let message = &mutation.messages()[index];
        if !message.kind.is_composer_input() {
            continue;
        }
        let record = if message.status() == InputStatus::Sending
            && let Some(id) = message.submission_id()
        {
            Some(submissions.submission(id)?.retire_for_stop()?)
        } else {
            None
        };
        match StopDisposition::of(message.status(), record.as_ref()) {
            StopDisposition::QueuedUnsent if !discard_queued => requeue(mutation, index)?,
            StopDisposition::QueuedUnsent | StopDisposition::KeptInExchange => {
                removed.push(index);
            }
            StopDisposition::Held
                if discard_queued && message.route() == Some(InputRoute::Steering) =>
            {
                removed.push(index);
            }
            StopDisposition::Held | StopDisposition::AwaitsRetry => {}
        }
    }
    for index in removed.into_iter().rev() {
        update.removed.push(mutation.remove(index).id.as_str().to_owned());
    }
    Ok(())
}

fn requeue(mutation: &mut QueueMutation<'_>, index: usize) -> Result<()> {
    let message = mutation.status_mut(index);
    message.intent = InputIntent::Queue;
    message.queue();
    message.revision = message
        .revision
        .checked_add(1)
        .context("input message revision exhausted")?;
    Ok(())
}
