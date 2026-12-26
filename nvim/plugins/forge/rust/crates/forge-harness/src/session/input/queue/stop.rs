//! Decide what Stop leaves in the live input queue.

use std::sync::Arc;

use crate::{
    error::{Context, Result},
    session::provider::submission::{SubmissionStatus, SubmissionStore},
};

use super::super::{InputKind, InputRoute, InputStatus, InputUpdate, mutation::QueueMutation};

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
            update
                .removed
                .push(mutation.remove(index).id.as_str().to_owned());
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
            InputKind::TaskEntry { .. } | InputKind::TaskFollowUp { .. }
        ) || message.status() != InputStatus::Sending
        {
            continue;
        }
        let Some(id) = message.submission_id() else {
            continue;
        };
        let record = submissions.submission(id)?.retire_for_stop()?;
        if !matches!(record.send_state, SubmissionStatus::Accepted) {
            stopped.push(index);
        }
    }
    for index in stopped.into_iter().rev() {
        update
            .removed
            .push(mutation.remove(index).id.as_str().to_owned());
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
        let discard = match message.status() {
            InputStatus::Queued => discard_queued && message.route() == Some(InputRoute::Steering),
            // A failed message waits for the user to retry, edit or remove it.
            InputStatus::Failed => false,
            // The stopped exchange keeps what the provider accepted.
            InputStatus::Accepted => true,
            InputStatus::Sending => {
                let unsent = match message.submission_id() {
                    Some(id) => {
                        submissions.submission(id)?.retire_for_stop()?.send_state
                            == SubmissionStatus::Cancelled
                    }
                    None => false,
                };
                if unsent && !discard_queued {
                    requeue(mutation, index)?;
                }
                !unsent || discard_queued
            }
        };
        if discard {
            removed.push(index);
        }
    }
    for index in removed.into_iter().rev() {
        update
            .removed
            .push(mutation.remove(index).id.as_str().to_owned());
    }
    Ok(())
}

fn requeue(mutation: &mut QueueMutation<'_>, index: usize) -> Result<()> {
    let message = mutation.status_mut(index);
    message.can_steer = false;
    message.queue();
    message.revision = message
        .revision
        .checked_add(1)
        .context("input message revision exhausted")?;
    Ok(())
}
