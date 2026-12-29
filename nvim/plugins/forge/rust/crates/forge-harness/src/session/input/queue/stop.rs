//! Decide what Stop leaves in the live input queue.

use {
  super::super::{InputRoute, InputStatus, InputUpdate, mutation::QueueMutation},
  crate::{
    error::{Context, Result},
    session::provider::submission::{SubmissionStatus, SubmissionStore},
  },
  std::sync::Arc,
};

/// Discard drafts Stop owns, preserving an unclaimed direct prompt in an idle
/// session.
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

/// Keep handed-off input in its exchange and return provably unsent input to
/// the queue.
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
            submissions.submission(id)?.retire_for_stop()?.send_state == SubmissionStatus::Cancelled
          },
          None => false,
        };
        if unsent && !discard_queued {
          requeue(mutation, index)?;
        }
        !unsent || discard_queued
      },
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
